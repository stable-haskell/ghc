#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Real full-upstream flagship tool builds + upstream test-suite runs.

Track ``flagship-apps`` P1 (``INV-FFI-004``): builds the real upstream
``alex`` and ``happy`` executables from the pinned offline Hackage
tarballs (``ghc-hackage-offline-tarballs`` store dir, hashes pinned in
``nix/hackage-tarballs.nix``) with each pinned native compiler variant
(``stock`` = nixpkgs GHC 9.14.1, ``stock-stable-ghc`` = pinned
stable-ghc-9.14 oracle), then runs each package's real upstream
``cabal test`` suite (``tests/Makefile`` over the sdist's own
``*.x``/``*.y`` grammars: generate, compile with the same variant
compiler, execute) and records pass counts. ``hscolour`` and
``ShellCheck`` sources are absent from the offline store, so they are
recorded as honest ``MISSING_OFFLINE_SOURCE`` (never fabricated);
where a real nix-built store binary exists (``ShellCheck`` 0.11.0) the
script runs live functional checks against that hash-verified binary
and labels it ``prebuilt-store-binary``.

``temurin-jar`` resolves a live ghc-style JVM compiler driver
(``--jar-compiler`` / ``LINUX9_JAR_COMPILER`` env /
``.build/install/bin/jvm-unknown-java25-ghc`` / native-cli build /
``PATH``; see ``_resolve_jar_compiler``) and, when one is genuinely
present, compiles the real upstream Wave 1 tools to ``.jar`` and runs
them via ``java -jar`` (``--version`` + Wave 1 e2e), comparing stdout
byte-identically against ``stock`` (``INV-TEST-004``). It is recorded
``BLOCKED_JVM_COMPILER`` only when no such executable resolves --
never synthesized. Receipts carry the real ``git rev-parse HEAD``
commit SHA (``commit_sha``) when the checkout is a git tree.

Kernel probes (Haskell reimplementations compiled with the oracle) are
never substituted: every passing record names a real upstream source
tarball SHA-256 (or a real store binary path + SHA-256) and the exact
commands run. Only the standard library is used. Children run
argv-style with a credential-stripped environment, in their own
process session, with whole-group ``SIGKILL`` plus reap on timeout.
Build scratch lives in a temporary directory outside the repository.
No network use anywhere: compilers and helper tools must resolve
under ``/nix/store`` (``INV-FFI-004``); anything else fails closed.

``--check`` rebuilds everything live and writes
``docs/reports/flagship-tools-real-receipt.json`` (sorted keys;
everything except measured ``wall_seconds`` is byte-stable across
reruns). Exit status: 0 no build/test failure and receipt valid
(documented ``MISSING``/``BLOCKED`` gaps allowed), 1 build/test
failure, corrupt source, or invalid receipt, 2 usage or missing
offline toolchain.

``--host`` selects the machine the receipt describes: ``local``
(default) or ``x86_64-linux-9`` (alias ``linux-9``), the canonical
Hetzner NixOS builder (addressing lives in ``scripts/remote_ssh.py``;
run the builder leg via ``scripts/remote_ssh.sh x86_64-linux-9
python3 <repo>/scripts/run_flagship_tools_real.py --check --host
x86_64-linux-9``). ``--check --host x86_64-linux-9`` on any other
kernel fails closed instead of mislabeling the run. ``--dry-run``
resolves toolchains/tarballs/pins and prints the execution plan as
JSON to stdout without building (a cross-host plan is allowed there;
the plan records whether it could execute here).

``--variant`` (repeatable, comma-separated) restricts the matrix to
canonical ``compiler_variants.py`` keys; ``--variant wave1`` selects
the Wave 1 flagship matrix (``alex``/``happy``/``hscolour`` across
``stock``/``ghc-ng-ncg``/``ghc-ng-llvm``/``temurin-jar``). Omitted,
every variant in ``VARIANTS`` is built. ``stock``/``stock-stable-ghc``
pins and commands are unchanged by selection.

``--ingest-into <status.json>`` merges the receipt's ``BUILT`` /
``PREBUILT_VERIFIED`` records into ``docs/reports/
flagship-apps-status.json`` with provenance checks (exact real binary
SHA-256, executed CLI probe output, canonical variant key; any
synthetic/mock pass is refused fail-closed). Sibling apps and variants
are preserved; probe/``apps`` content is never rewritten.
``--render-dashboard`` re-renders the FLAGSHIP-DASHBOARD artifacts
after a successful ingest. ``--dispatch-linux-9`` stages the drivers
plus tarball pins onto ``x86_64-linux-9`` via ``scripts/remote_ssh.sh
--rsync``, runs ``--check --host x86_64-linux-9`` there, fetches the
remote receipt back, and ingests it when ``--ingest-into`` is given.

``--wave1-e2e`` arms the Wave 1 end-to-end CLI probe stage: every
``BUILT`` variant additionally runs its real tool binary against a
real input (``alex``: ``tests/*.x -> .hs`` from the upstream sdist;
``happy``: ``tests/*.y -> .hs``, excluding the suite's own refusal
grammars; ``hscolour``: ``.hs -> .html``) and records the exact
SHA-256 of the input file, the generated output, and the captured
stdout in the receipt (``wave1_e2e`` per variant). A nonzero exit, a
missing/empty/echoed output, or placeholder/mock text in the product
refuses the variant fail-closed (``INV-TEST-004``/``INV-TEST-005``).

``hscolour`` renders via its required attached form ``-html -o<path>``
and its ``--version`` check is case-insensitive (real 1.25 prints
``hscolour 1.25``). ShellCheck 0.11.0 is discovered store-only (store
glob, then a store-resolved ``shellcheck`` on ``PATH``); when absent
offline (e.g. not pre-realized on ``x86_64-linux-9``) a Wave 1 run
records honest ``MISSING_OFFLINE_SOURCE`` without failing the
``alex``/``happy``/``hscolour`` gate, unless ``--require-shellcheck``
is given. Real functional ShellCheck checks run whenever a 0.11.0
binary is present.

``--linux9`` is shorthand for ``--host x86_64-linux-9``.
``--target-variant`` restricts the matrix exactly like ``--variant``
(both may be given; the union is built). ``--ghc PATH`` pins the
compiler for exactly one selected native variant (store-enforced,
``INV-FFI-004``); ``--jar-compiler PATH`` (or ``LINUX9_JAR_COMPILER``)
pins the ghc-style JVM driver for ``temurin-jar`` instead. With
``--dry-run`` the e2e inputs resolve to names only (nothing builds).
``--remote-workdir`` sets the Linux-9 staging dir (default
``/build/jvm-ghc-flagships``); the remote leg never runs ``muse``,
only the staged driver via a discovered store ``python3`` under a
bounded ``scripts/remote_ssh.sh`` timeout.

The Nix store root honors ``NIX_STORE_DIR`` (default ``/nix/store``)
so Linux-9 discovery never depends on hardcoded macOS paths.
``hscolour`` is a pinned offline source (``hscolour-1.25`` in
``nix/hackage-tarballs.nix``) with the same hash verification as
``alex``/``happy``: a realized store tarball is accepted as fallback
when the tarball dir lacks it, a nix-built ``bin/hscolour`` gets live
functional checks like ShellCheck, and anything else stays honest
``MISSING_OFFLINE_SOURCE``.
"""

from __future__ import annotations

import argparse
import glob
import hashlib
import json
import os
import platform
import re
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import time
from pathlib import Path

TOOL = "run_flagship_tools_real.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from compiler_variants import VARIANT_BY_KEY  # noqa: E402

DEFAULT_RECEIPT = ROOT / "docs" / "reports" / "flagship-tools-real-receipt.json"
PINS_FILE = ROOT / "nix" / "hackage-tarballs.nix"
ORACLE_MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
DEFAULT_STATUS = ROOT / "docs" / "reports" / "flagship-apps-status.json"
DASHBOARD_SCRIPT = ROOT / "scripts" / "render_flagship_dashboard.py"
REMOTE_SSH = ROOT / "scripts" / "remote_ssh.sh"
REMOTE_STAGE_DIR = "/tmp/flagship-tools-remote"

#: Canonical Wave 1 remote staging dir on ``x86_64-linux-9``
#: (``--remote-workdir`` default; ``REMOTE_STAGE_DIR`` stays only as
#: the legacy fallback constant).
WAVE1_REMOTE_WORKDIR = "/build/jvm-ghc-flagships"

#: Happy refusal grammars: the upstream suite feeds these to ``happy``
#: expecting a nonzero exit, so the e2e stage never uses them as
#: generation inputs.
_HAPPY_E2E_DENYLIST = frozenset({"error001.y", "bogus-token.y"})

#: Placeholder markers refused in a *generated product* (``INV-TEST-004`` /
#: ``INV-TEST-005``). Deliberately narrower than the ingest-wide
#: ``_SYNTHETIC_RE``: genuine Happy 2.1.7 codegen vocabulary tripped the
#: broad scan on the Linux-9 leg (``happySimulateReduce``,
#: "we need to simulate", "just some dummy",
#: "Implemented in `pop_items`"), so product text only refuses words
#: that never occur in real ``alex``/``happy``/``hscolour`` output
#: (verified against live generated files on ``x86_64-linux-9``).
_WAVE1_E2E_PRODUCT_RE = re.compile(
    r"mock|synthetic|fake|stub|fabricat|placeholder|prebaked"
    r"|hard-?coded-output",
    re.IGNORECASE)

#: Embedded fallback e2e inputs, used only when the unpacked sdist
#: ships no suitable ``tests/*.x`` / ``tests/*.y`` / ``*.hs`` file.
#: Each is a real minimal grammar/program for the tool at hand
#: (never a mock); sdist files are always preferred.
_WAVE1_E2E_FALLBACK_ALEX = (
    "E2E_Tiny.x",
    b'{\nmodule E2ETiny (scan) where\n}\n\n%wrapper "basic"\n\n'
    b'$alpha = [a-zA-Z]+\n\ntokens :-\n\n  $alpha  { \\s -> s }\n'
    b'  .       { \\_ -> "" }\n{\nscan :: String -> [String]\n'
    b'scan = alexScanTokens\n}\n',
)
_WAVE1_E2E_FALLBACK_HAPPY = (
    "E2E_Tiny.y",
    b'{\nmodule E2ETiny where\n}\n\n%name parseTiny\n%tokentype { Char }\n'
    b'%token\n  \'a\' { \'a\' }\n\n%%\n\nStart : \'a\'  { () }\n\n{\n}\n',
)
_WAVE1_E2E_FALLBACK_HSCOLOUR = (
    "E2E_Sample.hs",
    b'module E2ESample where\n\nhello :: String -> String\n'
    b'hello name = "Hello, " ++ name ++ "!"\n',
)

#: Markers that disqualify an ingest candidate as synthetic (never merged
#: into ``flagship-apps-status.json``). The scan runs over the candidate
#: entry's JSON; any hit fails the entry closed.
_SYNTHETIC_RE = re.compile(
    r"mock|synthetic|fake|stub|simulat|fabricat|placeholder|dummy|"
    r"prebaked|hard-?coded-output",
    re.IGNORECASE)

#: Variants in scope for this slice (canonical keys from
#: ``scripts/compiler_variants.py``). ``stock``/``stock-stable-ghc``
#: pins are unchanged; ``ghc-ng-ncg``/``ghc-ng-llvm`` resolve the
#: pinned ``ghc-ng`` store compiler with an explicit backend flag
#: (``-fasm``/``-fllvm``), and ``temurin-jar`` resolves a live
#: ghc-style JVM driver (``_resolve_jar_compiler``), staying honestly
#: ``BLOCKED_JVM_COMPILER`` only when none resolves.
VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
            "temurin-jar")

#: Wave 1 flagship matrix (w257-12): tools ``alex``/``happy``/
#: ``hscolour`` across ``stock``/``ghc-ng-ncg``/``ghc-ng-llvm``/
#: ``temurin-jar``. Select it with ``--variant wave1`` (alias) or the
#: explicit four-key spelling; ``--variant`` omitted keeps every
#: variant in ``VARIANTS`` (``stock-stable-ghc`` included).
WAVE1_TOOLS = ("alex", "happy", "hscolour")
WAVE1_VARIANTS = ("stock", "ghc-ng-ncg", "ghc-ng-llvm", "temurin-jar")

#: Native roles built with a real store ``ghc --make`` per variant.
NATIVE_ROLES = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm")

#: Explicit backend flags for the ``ghc-ng`` variants. ``stock`` and
#: ``stock-stable-ghc`` keep their byte-identical historical commands
#: (no extra flags), so oracle pins are never weakened.
_VARIANT_BACKEND_ARGV: dict[str, tuple[str, ...]] = {
    "ghc-ng-ncg": ("-fasm",),
    "ghc-ng-llvm": ("-fllvm",),
}

#: Live ghc-style JVM (``.hs -> .jar``) driver for ``temurin-jar``:
#: ``--jar-compiler`` wins, then ``LINUX9_JAR_COMPILER``, then the
#: in-tree install/native-cli builds, then ``PATH`` (mirrors
#: ``scripts/run_linux9_stratified_perf.py:discover_jar_compiler``).
#: Set-but-unresolvable fails closed; unset-and-absent returns
#: ``None`` (honest ``BLOCKED_JVM_COMPILER``, never synthesized).
JAR_COMPILER_ENV = "LINUX9_JAR_COMPILER"
JAR_COMPILER_BINARY = "jvm-unknown-java25-ghc"
JAR_COMPILER_CANDIDATES = (
    Path(".build") / "install" / "bin" / JAR_COMPILER_BINARY,
    Path(".build") / "native-cli" / "bin" / JAR_COMPILER_BINARY,
    Path(".build") / "native-cli" / "bin" / (JAR_COMPILER_BINARY
                                             + "-native"),
)

#: Tools in scope with the flagship-pinned versions.
TOOLS = (
    {"name": "alex", "package": "alex", "version": "3.5.4.0",
     "tarball": "alex-3.5.4.0.tar.gz"},
    {"name": "happy", "package": "happy", "version": "2.1.7",
     "tarball": "happy-2.1.7.tar.gz"},
    {"name": "hscolour", "package": "hscolour", "version": "1.25",
     "tarball": "hscolour-1.25.tar.gz"},
    {"name": "ShellCheck", "package": "ShellCheck", "version": "0.11.0",
     "tarball": None},
)

HAPPY_LIB_TARBALL = "happy-lib-2.1.7.tar.gz"

#: Host names accepted by ``--host``. ``local`` runs on this machine;
#: ``x86_64-linux-9`` (alias ``linux-9``) is the canonical Hetzner
#: NixOS builder (see ``scripts/remote_ssh.py`` ``LINUX_BUILDER_ALIAS``).
HOST_LOCAL = "local"
HOST_LINUX_9 = "x86_64-linux-9"
HOST_ALIASES = {"linux-9": HOST_LINUX_9}
KNOWN_HOSTS = (HOST_LOCAL, HOST_LINUX_9)


def _normalize_host(name: str) -> str:
    """Map ``linux-9`` to canonical ``x86_64-linux-9`` (else identity)."""
    return HOST_ALIASES.get(name, name)


def _store_root() -> Path:
    """Nix store root, honoring ``NIX_STORE_DIR`` (default ``/nix/store``).

    The same store layout is expected on macOS builders and the
    ``x86_64-linux-9`` Linux builder; the override exists so Linux-9
    discovery never depends on hardcoded macOS paths.
    """
    root = os.environ.get("NIX_STORE_DIR", "/nix/store").strip()
    return Path(root) if root else Path("/nix/store")


def _store_glob(pattern: str) -> list[str]:
    """``glob.glob`` with a ``/nix/store`` prefix honored from the env.

    Patterns written against the default store root are rewritten to
    ``NIX_STORE_DIR`` when set, so identical discovery code runs on
    macOS builders and ``x86_64-linux-9``.
    """
    root = str(_store_root())
    if pattern.startswith("/nix/store") and root != "/nix/store":
        pattern = root + pattern[len("/nix/store"):]
    return glob.glob(pattern)


def _check_host_gate(host: str, *, plat: str | None = None,
                     mach: str | None = None) -> str:
    """Normalize and enforce ``--host``; fail closed on mismatch.

    ``local`` always proceeds. ``x86_64-linux-9`` proceeds only on an
    x86_64 Linux kernel; anywhere else it fails closed with the remote
    command to run on the builder instead of silently recording a
    foreign run as Linux-9. ``plat``/``mach`` are injectable for tests.
    Returns the canonical host name.
    """
    canonical = _normalize_host(host)
    if canonical not in KNOWN_HOSTS:
        raise SystemExit(
            f"error: unknown --host: {host} "
            f"(expected one of: {', '.join(KNOWN_HOSTS)})")
    if canonical == HOST_LINUX_9:
        p = sys.platform if plat is None else plat
        m = platform.machine() if mach is None else mach
        if not (p.startswith("linux") and m == "x86_64"):
            raise SystemExit(
                f"error: --host x86_64-linux-9 requested on {p}/{m}: "
                "refusing to record a non-Linux-9 run as Linux-9. Run "
                "on the builder via: scripts/remote_ssh.sh "
                "x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_tools_real.py --check "
                "--host x86_64-linux-9")
    return canonical

COMPILE_TIMEOUT = 600.0
# Note [suite timeout budget]: upstream alex/happy suites compile dozens
# of test programs serially with ``ghc --make``; on a shared host under
# concurrent fleet load a single suite can exceed 15 minutes while making
# steady progress. The bound stays finite (fail closed on hangs) but must
# cover a loaded host; the pass/fail verdict itself is unchanged.
# Note [suite timeout budget 3600]: the 2026-11-29 live run showed steady
# honest progress past the old 1800s bound (alex stock 56/56 and
# stock-stable-ghc 81/81 cases produced and passing, 0 failed; happy
# needed 1522s/1791s to reach exit 0) while both alex ``make`` runs hit
# the wall with exit None. The verdict criteria are unchanged (make
# exit 0, every produced program exit 0); only the wall budget grows to
# cover a loaded host. Still finite: hangs fail closed as before.
# Note [suite timeout budget 7200]: serial upstream alex needs
# ~3.5ks for stock at the observed 32s/compile (56 bins per 1800s),
# leaving no margin at 3600 under fleet load (load avg ~58 on 10
# cores, 2026-11-29). The bound stays finite and fail-closed; only
# the hang-detection latency grows, never the verdict.
TEST_TIMEOUT = 7200.0
SHORT_TIMEOUT = 120.0


def _make_jobs() -> int:
    """Bounded parallel jobs for upstream ``tests/Makefile`` runs."""
    try:
        n = os.cpu_count() or 4
    except NotImplementedError:
        n = 4
    return max(1, min(16, n))

#: Nix base32 alphabet (RFC-draft ``nixbase32``), used by fixed-output
#: derivations in ``nix/hackage-tarballs.nix``.
_NIX_B32 = "0123456789abcdfghijklmnpqrsvwxyz"

#: Substrings (upper-cased) that disqualify an env var from reaching a
#: compiler or generated-program child.
_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

# Note [B3 Python Tooling Perf]: the per-variable seven-substring scan is
# one precompiled alternation probe. All literals are plain ``[A-Z]+``,
# so ``_SECRET_ENV_RE.search(k.upper())`` is true exactly when
# ``any(s in k.upper() ...)`` was; verdicts are byte-identical while the
# scrub drops from O(7) substring probes to one regex scan per variable.
_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))

def _compat_profile() -> dict[str, str]:
    """Compatibility profile with the LIVE platform machine slot.

    Historical receipts record ``aarch64`` (macOS builders); the field
    now follows ``platform.machine()`` so ``--host x86_64-linux-9``
    receipts honestly report ``x86_64`` instead of a hardcoded macOS
    value. Every other contract string is unchanged.
    """
    machine = platform.machine() or "unknown"
    return {
        "ghc_source": "9.14.1 pinned oracle "
        "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-native-oracle-9.14",
        "ghc_source_profile": "stable-ghc-9.14",
        "jstg_abi": "jstg-2.2-draft",
        "rts_abi": "ghc-jvm-rts-0.4-draft",
        "jvm": "Temurin 25.0.3+ (major 25)",
        "jvm_version": "25",
        "machine": f"{machine} 64-bit",
        "machine_model": "64-bit",
        "profiles": "pure + native (FFM opt-in)",
    }


COMPAT_PROFILE = _compat_profile()


def _sanitized_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    if extra:
        env.update(extra)
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None) -> dict:
    """Run one child argv-style with group cleanup; return a record."""
    env = _sanitized_env(extra_env)
    start = time.monotonic()
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(timeout=timeout)
        wall = time.monotonic() - start
        return {"command": [str(a) for a in argv],
                "exit_code": proc.returncode,
                "stdout": out.decode("utf-8", "replace"),
                "stderr": err.decode("utf-8", "replace")[-4000:],
                "wall_seconds": round(wall, 3), "timed_out": False}
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        wall = time.monotonic() - start
        return {"command": [str(a) for a in argv],
                "exit_code": None,
                "stdout": "", "stderr": "timeout-expired",
                "wall_seconds": round(wall, 3), "timed_out": True}


def _nix_b32_decode(s: str) -> bytes:
    """Decode nix base32 (LSB-first packing, string-reversed).

    Verified against ``nix-hash --to-base16`` on live store content:
    groups are consumed least-significant-bit first and the encoded
    string is stored most-significant group first, i.e. decode the
    reversed string LSB-first. E.g. ``1b8m03r63...icy5s`` decodes to
    ``ba7816bf...15ad`` (sha256 of ``abc``).
    """
    bits = 0
    nbits = 0
    out = bytearray()
    for ch in s.strip()[::-1]:
        idx = _NIX_B32.find(ch)
        if idx < 0:
            raise ValueError(f"bad nix base32 char: {ch!r}")
        bits |= idx << nbits
        nbits += 5
        while nbits >= 8:
            out.append(bits & 0xFF)
            bits >>= 8
            nbits -= 8
    return bytes(out)


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


# Note [B3 Python Tooling Perf]: the pins grammar is compiled once
# (``_parse_pins`` used to recompile per pins file); the pattern shape is
# unchanged so parsed ``(url, nix-sha256)`` triples are byte-identical.
_PINS_RE = re.compile(
    r'"([^"]+)"\s*=\s*fetchurl\s*\{\s*url\s*=\s*"([^"]+)"\s*;\s*'
    r'sha256\s*=\s*"([^"]+)"\s*;\s*\}', re.DOTALL)


def _parse_pins(pins_file: Path) -> dict[str, dict[str, str]]:
    """Parse ``nix/hackage-tarballs.nix`` ``name -> (url, nix-sha256)``."""
    text = pins_file.read_text(encoding="utf-8")
    # Note [B3 Python Tooling Perf]: module-level ``_PINS_RE`` (compiled
    # once) replaces the per-call ``re.compile``; same pattern, same
    # ``findall`` triples, byte-identical pins.
    pat = _PINS_RE
    pins: dict[str, dict[str, str]] = {}
    for name, url, digest in pat.findall(text):
        pins[name] = {"url": url, "nix_sha256": digest,
                      "sha256": _nix_b32_decode(digest).hex()}
    return pins


def _refuse_unless_store(path: str, *, what: str) -> Path:
    """Fail closed unless ``path`` resolves under the Nix store root.

    ``INV-FFI-004``: Homebrew (``/opt/homebrew``), ``/usr/local``,
    and every other non-store toolchain is refused, never used. The
    root honors ``NIX_STORE_DIR`` so ``x86_64-linux-9`` discovery
    never depends on a hardcoded macOS path.
    """
    p = Path(path)
    prefix = str(_store_root()).rstrip("/") + "/"
    if not str(p).startswith(prefix):
        raise SystemExit(
            f"error: refused non-store {what}: {path} (INV-FFI-004)")
    return p


def _resolve_tarball_dir(override: str | None) -> Path | None:
    """Locate the realized ``ghc-hackage-offline-tarballs`` store dir."""
    if override:
        cand = Path(override)
        return cand if cand.is_dir() else None
    cands = sorted(
        p for p in _store_glob("/nix/store/*-ghc-hackage-offline-tarballs")
        if p.endswith(".drv") is False and Path(p).is_dir())
    return Path(cands[0]) if cands else None


def _store_tarball_fallback(name: str) -> Path | None:
    """Realized store copy of one Hackage tarball (hscolour provisioning).

    Fixed-output ``fetchurl`` realizations land directly in the store
    as ``<hash>-<name>``; when the offline tarball dir lacks ``name``,
    the first realized regular file is accepted as a candidate. It is
    still SHA-256-verified against ``nix/hackage-tarballs.nix`` before
    use, so a stale or foreign file fails closed like a corrupt one.
    """
    cands = sorted(
        p for p in _store_glob(f"/nix/store/*-{name}")
        if not p.endswith(".drv") and Path(p).is_file())
    return Path(cands[0]) if cands else None


#: Store globs (hash-agnostic, ``INV-FFI-004``) probed for the
#: pinned ``ghc-ng`` compiler backing ``ghc-ng-ncg``/``ghc-ng-llvm``.
_GHC_NG_GLOBS = ("/*-ghc-ng-*/bin/ghc", "/*-stable-ghc-ng-*/bin/ghc",
                 "/*-ghc-9.14*-ng-*/bin/ghc")


def _resolve_ghc_ng(role: str) -> Path:
    """First executable ``ghc-ng`` store binary for ``role``.

    Hash-agnostic globs only (never a hardcoded store hash); no
    candidate fails closed with a ``variant-toolchain-unavailable``
    ``SystemExit`` the caller records as honest ``BLOCKED_COMPILER``.
    """
    cands: list[str] = []
    for pat in _GHC_NG_GLOBS:
        cands.extend(
            p for p in _store_glob(f"/nix/store{pat}")
            if Path(p).is_file() and os.access(p, os.X_OK))
    if not cands:
        raise SystemExit(
            f"error: no {role} compiler in {_store_root()} "
            "(variant-toolchain-unavailable)")
    return Path(sorted(cands)[0])


def _parse_variant_selection(raw: list[str] | None) -> tuple[str, ...]:
    """Resolve ``--variant`` flags to canonical variant keys.

    ``None``/empty keeps every variant in ``VARIANTS`` (historical
    default, ``stock-stable-ghc`` included). Flags are repeatable and
    comma-separated; ``wave1`` is the Wave 1 matrix alias
    (``stock,ghc-ng-ncg,ghc-ng-llvm,temurin-jar``). Unknown keys fail
    closed with ``SystemExit`` (CLI maps to exit 2). Duplicates are
    dropped, order preserved.
    """
    if not raw:
        return VARIANTS
    wanted: list[str] = []
    for item in raw:
        for part in item.split(","):
            key = part.strip()
            if not key:
                continue
            if key == "wave1":
                for wave_key in WAVE1_VARIANTS:
                    if wave_key not in wanted:
                        wanted.append(wave_key)
                continue
            if key not in VARIANT_BY_KEY:
                raise SystemExit(
                    f"error: unknown --variant: {key} "
                    f"(expected one of: {', '.join(VARIANT_BY_KEY)}, "
                    "or wave1)")
            if key not in wanted:
                wanted.append(key)
    if not wanted:
        raise SystemExit("error: --variant given with no variant keys")
    return tuple(wanted)


def _apply_ghc_override(selected: tuple[str, ...],
                        ghc: str | None) -> dict[str, str]:
    """Map ``--ghc PATH`` to exactly one selected native variant role.

    Fail closed unless ``--ghc`` names the single native compiler it
    replaces: ambiguous (several native ``--target-variant`` keys) or
    JVM-only selections are refused (``temurin-jar`` takes
    ``--jar-compiler`` instead), and the path itself must resolve
    under the Nix store (``INV-FFI-004``).
    """
    if not ghc:
        return {}
    native = [v for v in selected if v in NATIVE_ROLES]
    if len(native) != 1:
        raise SystemExit(
            "error: --ghc needs exactly one native --target-variant "
            f"(got {', '.join(native) or 'none'}; use --jar-compiler "
            "for temurin-jar)")
    _refuse_unless_store(ghc, what=f"{native[0]} compiler")
    return {native[0]: ghc}


def _resolve_jar_compiler(explicit: str | None = None) -> Path | None:
    """Resolve a live ghc-style JVM driver, or ``None`` if absent.

    Precedence: ``explicit`` (``--jar-compiler``) > ``LINUX9_JAR_COMPILER``
    env > ``ROOT/.build/install/bin/jvm-unknown-java25-ghc`` >
    ``ROOT/.build/native-cli/bin/jvm-unknown-java25-ghc[-native]`` >
    ``PATH``. An explicit/env value that does not resolve to an
    executable file fails closed (``SystemExit``); only a genuinely
    absent driver returns ``None`` (the caller then records honest
    ``BLOCKED_JVM_COMPILER``). Unlike native compilers the jar driver
    is a repo-local install artifact, so no store check applies.
    """
    candidate = explicit or os.environ.get(JAR_COMPILER_ENV)
    if candidate:
        p = Path(candidate)
        if not p.is_absolute() and not p.is_file():
            p = ROOT / candidate
        found = p if (p.is_file() and os.access(p, os.X_OK)) else None
        if found is None:
            which = shutil.which(candidate)
            found = Path(which) if which else None
        if found is None:
            raise SystemExit(
                f"error: jar compiler {candidate!r} does not resolve "
                f"(want --jar-compiler / {JAR_COMPILER_ENV} naming an "
                f"executable ghc-style {JAR_COMPILER_BINARY} driver)")
        return found
    for rel in JAR_COMPILER_CANDIDATES:
        in_tree = ROOT / rel
        if in_tree.is_file() and os.access(in_tree, os.X_OK):
            return in_tree
    which = shutil.which(JAR_COMPILER_BINARY)
    return Path(which) if which else None


def _jar_compiler_version(jar_compiler: Path) -> str:
    """Live ``--version`` string of a jar driver; fail closed if broken."""
    rec = _run_child([str(jar_compiler), "--version"], cwd=ROOT,
                     timeout=SHORT_TIMEOUT)
    version = (rec["stdout"] + rec["stderr"]).strip()
    if rec["exit_code"] != 0 or not version:
        raise SystemExit(
            f"error: jar compiler broken: {jar_compiler}: {version!r}")
    return version


def _is_jar_compiler_record(variant: str, comp: dict) -> bool:
    """True when a compiler record names a resolved jar driver."""
    if variant != "temurin-jar" or not isinstance(comp, dict):
        return False
    if comp.get("jar_compiler"):
        return True
    return Path(str(comp.get("path", ""))).name in (
        JAR_COMPILER_BINARY, JAR_COMPILER_BINARY + "-native")


def _git_head_sha() -> str | None:
    """Real ``git rev-parse HEAD`` SHA of this checkout, or ``None``.

    ``None`` only when not a git tree / git unavailable / malformed
    output -- a SHA is never invented.
    """
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "HEAD"], cwd=str(ROOT),
            capture_output=True, text=True, timeout=SHORT_TIMEOUT,
            env=_sanitized_env())
    except (OSError, subprocess.TimeoutExpired):
        return None
    sha = proc.stdout.strip().lower()
    if proc.returncode != 0 or not re.fullmatch(r"[0-9a-f]{40,64}", sha):
        return None
    return sha


def _resolve_compiler(role: str, override: str | None) -> tuple[Path, str]:
    """Resolve a pinned native compiler; fail closed off-store.

    ``stock`` is the nixpkgs GHC 9.14.1 store build; ``stock-stable-ghc``
    is the canonical oracle bound in ``artifacts/native-ghc/manifest.json``;
    ``ghc-ng-ncg``/``ghc-ng-llvm`` resolve the pinned ``ghc-ng`` store
    build (backend flags are applied by the build recipes, not here).
    An explicit ``--ghc`` override replaces the pinned binary of any
    single native role (still store-enforced, ``INV-FFI-004``).
    """
    if override:
        if role not in NATIVE_ROLES:
            raise SystemExit(
                f"error: --ghc override not supported for {role}")
        ghc = _refuse_unless_store(override, what=f"{role} compiler")
    elif role == "stock-stable-ghc":
        manifest = json.loads(ORACLE_MANIFEST.read_text(encoding="utf-8"))
        ghc = Path(manifest["nix_output_path"]) / "bin" / "ghc"
    elif role == "stock":
        cands = sorted(
            p for p in _store_glob("/nix/store/*-ghc-9.14.1/bin/ghc")
            if Path(p).is_file() and os.access(p, os.X_OK))
        if not cands:
            raise SystemExit(
                f"error: no stock ghc-9.14.1 in {_store_root()}")
        ghc = Path(cands[0])
    elif role in ("ghc-ng-ncg", "ghc-ng-llvm"):
        ghc = _resolve_ghc_ng(role)
    else:
        raise SystemExit(f"error: unknown compiler role: {role}")
    _refuse_unless_store(str(ghc), what=f"{role} compiler")
    if not (ghc.is_file() and os.access(ghc, os.X_OK)):
        raise SystemExit(f"error: compiler missing: {ghc}")
    rec = _run_child([str(ghc), "--version"], cwd=ROOT,
                     timeout=SHORT_TIMEOUT)
    version = (rec["stdout"] + rec["stderr"]).strip()
    if rec["exit_code"] != 0 or "version" not in version:
        raise SystemExit(f"error: compiler broken: {ghc}: {version!r}")
    return ghc, version


def _resolve_store_bin(pattern: str, exe: str) -> Path | None:
    """First executable ``exe`` under a store ``<pattern>`` dir."""
    for cand in sorted(_store_glob(pattern)):
        if cand.endswith(".drv"):
            continue
        p = Path(cand) / exe
        if p.is_file() and os.access(p, os.X_OK):
            return p
    return None


def _resolve_store_cc() -> Path | None:
    """Store C compiler for GHC's C preprocessor stage (``INV-FFI-004``).

    Prefers a ``gcc-wrapper`` ``cc`` (wrapper ``bin/`` carries both
    ``cc`` and ``gcc``), then wrapper ``gcc``, then a bare store
    ``gcc``. ``None`` means no store C compiler exists and the run
    must fail closed (a remote non-interactive ``PATH`` typically has
    no ambient ``cc`` at all; GHC aborts with ``could not execute:
    `gcc'`` instead of compiling).
    """
    for pattern, exe in (("/nix/store/*-gcc-wrapper-*/bin", "cc"),
                         ("/nix/store/*-gcc-wrapper-*/bin", "gcc"),
                         ("/nix/store/*-gcc-*/bin", "gcc")):
        found = _resolve_store_bin(pattern, exe)
        if found is not None:
            return found
    return None


def _missing_helpers(tool_bins: dict[str, Path | None]) -> list[str]:
    """Fail-closed problems for store helper tools that did not resolve.

    ``cc`` is required like ``make``/``diff``/``sed``/``coreutils``:
    without a store C compiler on the child ``PATH``, GHC's C
    preprocessor stage aborts (``could not execute: `gcc'``) on hosts
    whose ambient ``PATH`` has no ``cc`` (e.g. the Linux-9 builder's
    non-interactive shell).
    """
    return [f"helper tool missing in {_store_root()}: {key}"
            for key, val in tool_bins.items() if val is None]


def _store_hash(path: Path) -> str:
    """``nix-store -q --hash`` identity of a store path (or ``unknown``)."""
    try:
        proc = subprocess.run(
            ["nix-store", "-q", "--hash", str(path)],
            capture_output=True, text=True, timeout=60,
            env=_sanitized_env())
    except (OSError, subprocess.TimeoutExpired):
        return "unknown"
    if proc.returncode != 0:
        return "unknown"
    return proc.stdout.strip()


def _safe_unpack(tarball: Path, dest: Path) -> Path:
    """Unpack a tarball fail-closed; return the single top directory."""
    with tarfile.open(tarball, "r:gz") as tf:
        members = tf.getmembers()
        for m in members:
            name = m.name
            if name.startswith("/") or ".." in Path(name).parts:
                raise ValueError(f"refused unsafe tar member: {name!r}")
        tf.extractall(dest)
    tops = sorted(p for p in dest.iterdir() if p.is_dir())
    if len(tops) != 1:
        raise ValueError(f"expected one top dir in {tarball.name}, "
                         f"found {[p.name for p in tops]}")
    return tops[0]


def _write_paths_module(dest: Path, module: str, version: tuple[int, ...],
                        datadir: Path | None) -> Path:
    """Write a cabal-equivalent ``Paths_*`` module (harness, recorded)."""
    ver = ", ".join(str(v) for v in version)
    lines = [f"module {module} (version, getDataDir, getDataFileName) where",
             "",
             "import Data.Version (Version(..))",
             "",
             "version :: Version",
             f"version = Version [{ver}] []",
             ""]
    if datadir is None:
        lines += ["getDataDir :: IO FilePath",
                  'getDataDir = return "."',
                  ""]
    else:
        lines += ["getDataDir :: IO FilePath",
                  f'getDataDir = return "{datadir}"',
                  ""]
    lines += ["getDataFileName :: FilePath -> IO FilePath",
              'getDataFileName name = fmap (++ ("/" ++ name)) getDataDir',
              ""]
    dest.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return dest


def _system_libs(binary: Path) -> tuple[list[str], str]:
    """Dynamic-library dependencies of a built binary (inspection only)."""
    if sys.platform == "darwin":
        otool = shutil.which("otool") or "/usr/bin/otool"
        rec = _run_child([otool, "-L", str(binary)],
                         cwd=ROOT, timeout=SHORT_TIMEOUT)
    else:
        ldd = shutil.which("ldd") or "ldd"
        rec = _run_child([ldd, str(binary)], cwd=ROOT,
                         timeout=SHORT_TIMEOUT)
    if rec["exit_code"] != 0:
        return [], "inspect-failed"
    libs = sorted(
        line.strip() for line in rec["stdout"].splitlines()[1:]
        if line.strip())
    return libs, rec["command"][0]


def _check_system_libs(libs: list[str]) -> list[str]:
    """Refuse Homebrew/system-local linkage (``INV-FFI-004``)."""
    bad = [lib for lib in libs
           if ("/opt/homebrew/" in lib or "/usr/local/" in lib
               or "/opt/local/" in lib)]
    return [f"refused non-store linkage (INV-FFI-004): {lib}"
            for lib in bad]


def _build_alex(src: Path, ghc: Path, out_bin: Path,
                autogen: Path, path: str,
                backend_argv: tuple[str, ...] = ()) -> dict:
    """Compile the real upstream alex executable with ``ghc --make``.

    ``path`` is the store-helper ``PATH`` (leading with the store
    ``cc`` dir): ``ghc --make`` shells out to ``gcc`` for CPP modules
    and remote non-interactive shells have no ambient C compiler.
    """
    _write_paths_module(autogen / "Paths_alex.hs", "Paths_alex",
                        (3, 5, 4, 0), src / "data")
    # Note [Cabal extension semantics]: only ``default-extensions``
    # from the upstream ``.cabal`` stanza are enabled here (plus its
    # ``default-language``); ``other-extensions`` merely declares
    # extensions enabled by per-module ``LANGUAGE`` pragmas. Enabling
    # the whole ``other-extensions`` list (e.g. ``OverloadedLists``
    # for ``Main.hs``) would break modules that upstream builds
    # without it.
    argv = [str(ghc), "--make", "-O1", "-rtsopts",
            *backend_argv,
            f"-i{src / 'src'}", f"-i{autogen}",
            "-XHaskell2010",
            "-XDeriveFunctor", "-XPatternSynonyms",
            "-XScopedTypeVariables", "-XTupleSections",
            str(src / "src" / "Main.hs"), "-o", str(out_bin)]
    rec = _run_child(argv, cwd=src, timeout=COMPILE_TIMEOUT,
                     extra_env={"PATH": path})
    return rec


def _resolve_unlit(ghc: Path) -> tuple[list[str], dict | None]:
    """Literate-preprocessor override for compilers lacking ``unlit``.

    ``happy``'s ``app/Main.lhs`` needs GHC's ``unlit`` helper, which the
    pinned oracle bundle does not install next to ``ghc`` (``bin/``
    holds only ``ghc``) but ships inside its own closure at
    ``e4-host-ghc/bin/unlit``. When the default sibling
    (``<root>/bin/unlit``) is absent but that same-closure companion
    exists, compile with ``-pgmL`` pointing at it; the override and the
    helper's SHA-256 are recorded in the receipt. Anything off-store or
    absent fails closed (``INV-FFI-004``): no silent host ``unlit``.
    Returns ``(extra_argv, provenance_record_or_None)``.
    """
    # Replicate GHC's own lookup: the error message names
    # ``<libdir>/../bin/unlit`` (stock: ``lib/ghc-9.14.1/lib/../bin``,
    # which ships ``unlit``; oracle: ``lib/../bin`` == ``bin/``, absent).
    rec = _run_child([str(ghc), "--print-libdir"], cwd=ROOT,
                     timeout=SHORT_TIMEOUT)
    libdir = Path(rec["stdout"].strip())
    if rec["exit_code"] != 0 or not str(libdir):
        raise SystemExit(f"error: cannot locate libdir for {ghc}")
    default = (libdir / ".." / "bin" / "unlit").resolve()
    if default.is_file():
        _refuse_unless_store(str(default), what="unlit preprocessor")
        return [], None
    companion = ghc.parent.parent / "e4-host-ghc" / "bin" / "unlit"
    if companion.is_file():
        _refuse_unless_store(str(companion), what="unlit preprocessor")
        return [f"-pgmL{companion}"], {
            "unlit": str(companion),
            "unlit_sha256": _sha256_file(companion),
            "reason": "oracle bundle lacks bin/unlit; same-closure "
                      "e4-host-ghc companion used explicitly",
        }
    raise SystemExit(
        f"error: no store unlit for literate build with {ghc} "
        f"(INV-FFI-004)")


def _build_happy(src: Path, lib_src: Path, ghc: Path, out_bin: Path,
                 autogen: Path, path: str,
                 backend_argv: tuple[str, ...] = ()) -> dict:
    """Compile the real upstream happy executable with ``ghc --make``.

    ``path`` is the store-helper ``PATH`` (see ``_build_alex``): the
    ``happy`` sources need ``-XCPP`` and the builder shell has no
    ambient ``gcc``.
    """
    _write_paths_module(autogen / "Paths_happy.hs", "Paths_happy",
                        (2, 1, 7), None)
    happy_paths = autogen / "Happy"
    happy_paths.mkdir(parents=True, exist_ok=True)
    _write_paths_module(happy_paths / "Paths.hs", "Happy.Paths",
                        (2, 1, 7), lib_src / "data")
    incs = ([f"-i{src / 'app'}"]
            + [f"-i{lib_src / d}"
               for d in ("grammar/src", "frontend/src", "tabular/src",
                         "backend-lalr/src", "backend-glr/src")])
    # ``happy-lib`` internal libraries import the common stanza, which
    # additionally defaults ``PatternGuards``; it is enabled here for
    # the same reason (see Note [Cabal extension semantics] above).
    unlit_argv, unlit_prov = _resolve_unlit(ghc)
    argv = [str(ghc), "--make", "-O1", "-rtsopts", *incs,
            *backend_argv,
            f"-i{autogen}", *unlit_argv,
            "-XHaskell98", "-XCPP", "-XMagicHash", "-XFlexibleContexts",
            "-XNamedFieldPuns", "-XPatternGuards",
            "-Wall", "-Wno-incomplete-uni-patterns",
            str(src / "app" / "Main.lhs"), "-o", str(out_bin)]
    rec = _run_child(argv, cwd=src, timeout=COMPILE_TIMEOUT,
                     extra_env={"PATH": path})
    if unlit_prov is not None:
        rec["unlit_provenance"] = unlit_prov
    return rec


#: Upstream suite runners this script executes (never reimplementations).
KNOWN_SUITE_RUNNERS = ("tests/Makefile", "cabal-test", "functional-check",
                       "unavailable")


def _describe_suite(top: Path, name: str) -> dict:
    """Describe the executable upstream suite inside an unpacked sdist.

    ``alex``/``happy`` sdists ship ``tests/Makefile`` (generate with
    the freshly built tool, compile with the same-variant compiler,
    execute) but NOT the ``test.hs`` driver their ``.cabal``
    ``test-suite`` stanzas reference, so ``cabal test`` cannot run
    offline from the sdist; ``Setup.hs`` is present but its stanza
    deps are unregistered offline, so the build goes through
    ``ghc --make`` with the stanza's own ``default-extensions`` /
    ``default-language``. The record names the executed runner and why
    the alternatives are unavailable.
    """
    _ = name
    tests_dir = top / "tests"
    makefile = tests_dir / "Makefile"
    setup = top / "Setup.hs"
    cabal_files = sorted(p.name for p in top.glob("*.cabal"))
    drivers = (sorted(p.name for p in tests_dir.glob("test*.hs"))
               if tests_dir.is_dir() else [])
    if makefile.is_file():
        runner = "tests/Makefile"
        reason = ("shipped upstream suite: generate with the built tool, "
                  "compile with the same-variant compiler, execute; "
                  "cabal test-suite drivers "
                  f"({'none shipped' if not drivers else ', '.join(drivers)}) "
                  "are not runnable offline from the sdist")
    elif drivers:
        runner = "cabal-test"
        reason = "cabal test-suite driver shipped in sdist"
    else:
        runner = "unavailable"
        reason = "no tests/Makefile and no cabal test-suite driver in sdist"
    return {
        "runner": runner,
        "reason": reason,
        "makefile": makefile.is_file(),
        "setup_hs": setup.is_file(),
        "cabal_files": cabal_files,
        "shipped_test_drivers": drivers,
    }


def _cabal_exe_info(top: Path) -> tuple[str, str, str]:
    """``(cabal_file, main-is, default-language-flag)`` of the exe stanza.

    Parsed from the sdist's own ``.cabal`` file so the ``ghc --make``
    build honors the upstream stanza without hardcoding per-tool
    knowledge. Unknown languages fail closed (no silent default).
    """
    cabals = sorted(top.glob("*.cabal"))
    if not cabals:
        raise SystemExit(f"error: no .cabal file in {top}")
    text = cabals[0].read_text(encoding="utf-8")
    lines = text.splitlines()
    start: int | None = None
    for i, line in enumerate(lines):
        if line.strip().lower().startswith("executable "):
            start = i
            break
    if start is None:
        raise SystemExit(
            f"error: no executable stanza in {cabals[0].name}")
    end = len(lines)
    for j in range(start + 1, len(lines)):
        if lines[j] and not lines[j][0].isspace():
            end = j
            break
    main_is: str | None = None
    language = ""
    for line in lines[start + 1: end]:
        stripped = line.strip()
        low = stripped.lower()
        if low.startswith("main-is:"):
            main_is = stripped.split(":", 1)[1].strip()
        elif low.startswith("default-language:"):
            language = stripped.split(":", 1)[1].strip()
    if not main_is:
        raise SystemExit(
            f"error: no executable main-is in {cabals[0].name}")
    # Note [Cabal default language]: an empty or absent
    # ``default-language`` (as in alex's exe stanza) means Cabal's own
    # default, Haskell2010 — not a refusal.
    language = language or "Haskell2010"
    flags = {"haskell2010": "-XHaskell2010", "haskell98": "-XHaskell98",
             "ghc2021": "-XGHC2021", "ghc2024": "-XGHC2024"}
    flag = flags.get(language.lower())
    if flag is None:
        raise SystemExit(
            f"error: unsupported default-language in {cabals[0].name}: "
            f"{language!r}")
    return cabals[0].name, main_is, flag


def _cabal_exe_extra_flags(top: Path) -> tuple[list[str], list[str]]:
    """``(-X`` extensions, ``cpp-options``)`` of the exe stanza.

    Parsed from the sdist's own ``.cabal`` file so the ``ghc --make``
    build honors the upstream stanza without hardcoding per-tool
    knowledge. Only ``default-extensions`` (enabled globally, exactly
    like the ``alex``/``happy`` recipes do) and ``cpp-options``
    (defines the sources require, e.g. hscolour's ``-DMAJOR=1
    -DMINOR=25`` without which its ``version`` binding fails to
    compile) are honored; ``other-extensions`` stay per-module (see
    Note [Cabal extension semantics]) and ``ghc-options`` are never
    passed through. Both lists are empty when the stanza names
    neither; anything else in the stanza is ignored, never invented.
    """
    cabals = sorted(top.glob("*.cabal"))
    if not cabals:
        raise SystemExit(f"error: no .cabal file in {top}")
    lines = cabals[0].read_text(encoding="utf-8").splitlines()
    start: int | None = None
    for i, line in enumerate(lines):
        if line.strip().lower().startswith("executable "):
            start = i
            break
    if start is None:
        raise SystemExit(
            f"error: no executable stanza in {cabals[0].name}")
    end = len(lines)
    for j in range(start + 1, len(lines)):
        if lines[j] and not lines[j][0].isspace():
            end = j
            break
    # Note [stanza field indentation]: in both old and new Cabal
    # formats the stanza body fields share one indent level while
    # continued values indent deeper, so a ``Key:`` line at or above
    # the first field's indent starts a new field and deeper lines
    # continue the current one.
    ext_parts: list[str] = []
    cpp_parts: list[str] = []
    current: list[str] | None = None
    base_indent: int | None = None
    for line in lines[start + 1: end]:
        if not line.strip():
            continue
        indent = len(line) - len(line.lstrip())
        stripped = line.strip()
        key, sep, value = stripped.partition(":")
        is_field = (
            bool(sep) and re.fullmatch(r"[A-Za-z][A-Za-z0-9_-]*", key)
            is not None
            and (base_indent is None or indent <= base_indent))
        if is_field:
            if base_indent is None:
                base_indent = indent
            lowered = key.lower()
            if lowered == "default-extensions":
                current = ext_parts
            elif lowered == "cpp-options":
                current = cpp_parts
            else:
                current = None
            if current is not None:
                current.append(value.strip())
        elif current is not None:
            current.append(stripped)
    ext_flags = [f"-X{name.strip()}"
                 for name in " ".join(ext_parts).split(",")
                 if name.strip()]
    cpp_flags = " ".join(cpp_parts).split()
    return ext_flags, cpp_flags


def _build_hscolour(src: Path, ghc: Path, out_bin: Path,
                    autogen: Path, path: str,
                    backend_argv: tuple[str, ...] = ()) -> dict:
    """Compile the real upstream hscolour executable with ``ghc --make``.

    Entry point, language, stanza extensions, and ``cpp-options`` come
    from the sdist's own ``.cabal`` executable stanza (see
    ``_cabal_exe_info``/``_cabal_exe_extra_flags``); ``hscolour`` ships
    no upstream test suite, so verification is a live functional check
    (see ``_check_hscolour``), recorded as ``functional-check``.
    ``path`` is the store-helper ``PATH`` (see ``_build_alex``).
    """
    cabal_name, main_is, lang_flag = _cabal_exe_info(src)
    ext_flags, cpp_flags = _cabal_exe_extra_flags(src)
    argv = [str(ghc), "--make", "-O1", "-rtsopts", *backend_argv,
            f"-i{src}",
            f"-i{autogen}", lang_flag, *ext_flags, *cpp_flags,
            str(src / main_is), "-o", str(out_bin)]
    rec = _run_child(argv, cwd=src, timeout=COMPILE_TIMEOUT,
                     extra_env={"PATH": path})
    rec["cabal_file"] = cabal_name
    rec["main_is"] = main_is
    rec["stanza_ext_flags"] = ext_flags
    rec["stanza_cpp_flags"] = cpp_flags
    return rec


def _hscolour_render_argv(binary: Path, input_path: Path,
                          out_path: Path,
                          prefix: tuple[str, ...] = ()) -> list[str]:
    """Real ``hscolour`` render argv: ``-html`` + attached ``-o<path>``.

    Real ``HsColour`` 1.25 requires the output flag attached to its
    argument (``-o<path>``); the two-arg ``-o <path>`` form is refused
    by the real binary (senior RCA, ``job-1709`` Wave 1 run). HTML
    mode is explicit via ``-html``.
    """
    return [*prefix, str(binary), "-html", f"-o{out_path}",
            str(input_path)]


def _check_hscolour(binary: Path, work: Path, path: str,
                    prefix: tuple[str, ...] = ()) -> tuple[dict,
                                                           list[str]]:
    """Run live functional checks with a real ``hscolour`` binary.

    ``hscolour`` ships no upstream test suite; the check runs the real
    binary (``--version`` plus colorizing a sample Haskell file) and
    requires exit 0 with the sample identifier echoed through rendered
    HTML. Real 1.25 prints ``hscolour 1.25`` (lowercase), so the
    version check is case-insensitive.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    sample = work / "Sample.hs"
    sample.write_text(
        "module Sample where\n\nhello :: String -> String\n"
        "hello name = \"Hello, \" ++ name ++ \"!\"\n",
        encoding="utf-8")
    ver = _run_child([*prefix, str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    version = (ver["stdout"] + ver["stderr"]).strip()
    out_path = work / "Sample.html"
    run = _run_child(_hscolour_render_argv(binary, sample, out_path,
                                           prefix),
                     cwd=work, timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path})
    rendered = ""
    if out_path.is_file():
        rendered = out_path.read_text(encoding="utf-8", errors="replace")
    ok_version = ver["exit_code"] == 0 and "hscolour" in version.lower()
    ok_run = (run["exit_code"] == 0 and not run["timed_out"]
              and "hello" in rendered
              and "<" in rendered and ">" in rendered)
    if not ok_version:
        problems.append(f"unexpected --version: {version!r}")
    if not ok_run:
        problems.append(
            f"sample render failed (exit={run['exit_code']})")
    libs, inspector = _system_libs(binary)
    problems.extend(_check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version,
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "render_record": {k: run[k] for k in
                          ("command", "exit_code", "wall_seconds",
                           "timed_out")},
        "render_bytes": len(rendered.encode("utf-8")),
        "render_sha256": hashlib.sha256(
            rendered.encode("utf-8")).hexdigest(),
        "system_libs": libs, "system_libs_inspector": inspector,
    }
    return functional, problems


def _wave1_e2e_input_name(tool: str, src: Path) -> str | None:
    """First suitable e2e input filename inside the unpacked sdist.

    ``alex`` uses the first ``tests/*.x`` grammar, ``happy`` the first
    ``tests/*.y`` grammar outside the refusal denylist, ``hscolour``
    the first top-level ``*.hs`` source. ``None`` selects the embedded
    fallback (see ``_wave1_e2e_inputs``).
    """
    if tool == "alex":
        cands = sorted(p.name for p in (src / "tests").glob("*.x"))
    elif tool == "happy":
        cands = sorted(p.name for p in (src / "tests").glob("*.y")
                       if p.name not in _HAPPY_E2E_DENYLIST)
    elif tool == "hscolour":
        cands = sorted(p.name for p in src.glob("*.hs"))
    else:
        raise SystemExit(f"error: no e2e input rule for {tool}")
    return cands[0] if cands else None


def _wave1_e2e_inputs(tool: str, src: Path,
                      work: Path) -> tuple[Path, str]:
    """Resolve the real e2e input file for ``tool``.

    Returns ``(path, origin)`` where ``origin`` is ``"sdist-tests"``
    (the upstream sdist's own grammar/source, used in place, never
    modified) or ``"embedded-fallback"`` (materialized under ``work``,
    only when the sdist ships no suitable file).
    """
    work.mkdir(parents=True, exist_ok=True)
    if tool == "alex":
        sub, fallback = Path("tests"), _WAVE1_E2E_FALLBACK_ALEX
    elif tool == "happy":
        sub, fallback = Path("tests"), _WAVE1_E2E_FALLBACK_HAPPY
    elif tool == "hscolour":
        sub, fallback = Path("."), _WAVE1_E2E_FALLBACK_HSCOLOUR
    else:
        raise SystemExit(f"error: no e2e input rule for {tool}")
    name = _wave1_e2e_input_name(tool, src)
    if name is not None:
        cand = src / sub / name
        if cand.is_file():
            return cand, "sdist-tests"
    fname, content = fallback
    dest = work / fname
    dest.write_bytes(content)
    return dest, "embedded-fallback"


def _run_wave1_e2e(*, tool: str, binary: Path, input_file: Path,
                   origin: str, work: Path,
                   path: str,
                   launcher: tuple[str, ...] = ()
                   ) -> tuple[dict | None, list[str]]:
    """Run the real built tool on a real input; return ``(record, problems)``.

    ``alex``/``happy`` generate ``.hs`` from the grammar file;
    ``hscolour`` renders ``.html`` from Haskell source. The record
    carries the exact SHA-256 of the input file, the generated output,
    and the captured stdout. ``None`` plus problems on any failure:
    nonzero exit, timeout, missing/empty output, byte-identical echo
    (a no-op mock that copies input to output), or placeholder/mock
    text in the product (``INV-TEST-004``/``INV-TEST-005``: a stub that
    prints canned text instead of generating is refused, never
    recorded as a pass).
    """
    work.mkdir(parents=True, exist_ok=True)
    try:
        input_bytes = input_file.read_bytes()
    except OSError as exc:
        return None, [f"{tool}: e2e input unreadable: {exc}"]
    if not input_bytes:
        return None, [f"{tool}: e2e input empty: {input_file.name}"]
    suffix = ".html" if tool == "hscolour" else ".hs"
    out_path = work / f"E2E_{input_file.stem}{suffix}"
    if out_path.exists():
        out_path.unlink()
    if tool == "hscolour":
        # Real HsColour requires ``-html`` + attached ``-o<path>``
        # (see ``_hscolour_render_argv``); alex/happy take ``-o <path>``.
        argv = _hscolour_render_argv(binary, input_file, out_path,
                                     launcher)
    else:
        argv = [*launcher, str(binary), str(input_file), "-o",
                str(out_path)]
    rec = _run_child(argv,
                     cwd=work, timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path})
    if rec["timed_out"]:
        return None, [f"{tool}: e2e run timed out ({input_file.name})"]
    if rec["exit_code"] != 0:
        return None, [f"{tool}: e2e run failed "
                      f"(exit={rec['exit_code']}, input={input_file.name})"]
    if not out_path.is_file():
        return None, [f"{tool}: e2e produced no output "
                      f"({out_path.name} missing)"]
    try:
        out_bytes = out_path.read_bytes()
    except OSError as exc:
        return None, [f"{tool}: e2e output unreadable: {exc}"]
    if not out_bytes:
        return None, [f"{tool}: e2e output empty ({out_path.name})"]
    if out_bytes == input_bytes:
        return None, [f"{tool}: e2e output echoes input "
                      "(no-op mock refused)"]
    text = out_bytes.decode("utf-8", "replace")
    hit = _WAVE1_E2E_PRODUCT_RE.search(text)
    if hit:
        return None, [f"{tool}: e2e output carries placeholder marker "
                      f"{hit.group(0)!r} (mock refused)"]
    lowered = text.lower()
    if tool == "alex" and "alex" not in lowered:
        return None, [f"{tool}: e2e output lacks generated lexer content"]
    if tool == "happy" and "happy" not in lowered:
        return None, [f"{tool}: e2e output lacks generated parser content"]
    if tool == "hscolour" and ("<" not in text or ">" not in text):
        return None, [f"{tool}: e2e output is not rendered HTML"]
    return {
        "tool": tool,
        "binary": str(binary),
        "binary_sha256": _sha256_file(binary),
        "input_file": input_file.name,
        "input_origin": origin,
        "input_sha256": hashlib.sha256(input_bytes).hexdigest(),
        "input_bytes": len(input_bytes),
        "command": [str(a) for a in rec["command"]],
        "exit_code": rec["exit_code"],
        "timed_out": rec["timed_out"],
        "wall_seconds": rec["wall_seconds"],
        "output_file": out_path.name,
        "output_sha256": hashlib.sha256(out_bytes).hexdigest(),
        "output_bytes": len(out_bytes),
        "stdout_sha256": hashlib.sha256(
            rec["stdout"].encode("utf-8")).hexdigest(),
        "stdout_bytes": len(rec["stdout"].encode("utf-8")),
    }, []


def _validate_wave1_e2e(rec: dict) -> list[str]:
    """Shape/contract checks for one variant's ``wave1_e2e`` record.

    Only called when the record carries ``wave1_e2e``; absence keeps
    legacy receipts valid. A present-but-tampered probe (malformed
    SHAs, failed exit, empty product) is a problem, never silently
    dropped.
    """
    problems: list[str] = []
    e2e = rec.get("wave1_e2e")
    if e2e is None:
        return []
    if not isinstance(e2e, dict):
        return ["wave1_e2e is not an object"]
    for key in ("input_sha256", "output_sha256", "stdout_sha256",
                "binary_sha256"):
        if not re.fullmatch(r"[0-9a-f]{64}", str(e2e.get(key, ""))):
            problems.append(f"wave1_e2e: malformed {key}")
    if e2e.get("exit_code") != 0 or e2e.get("timed_out"):
        problems.append("wave1_e2e: probe did not exit 0")
    if not e2e.get("output_bytes"):
        problems.append("wave1_e2e: empty generated product")
    if not e2e.get("input_bytes"):
        problems.append("wave1_e2e: empty probe input")
    return problems


def _tool_path(tool_bins: dict[str, Path | None]) -> str:
    """``PATH`` with pinned store helper tools first (``INV-FFI-004``).

    The store ``cc`` dir comes first: GHC's C preprocessor stage
    shells out to ``gcc``, and remote non-interactive shells have no
    ambient C compiler.
    """
    dirs: list[str] = []
    for key in ("cc", "make", "diff", "sed", "coreutils"):
        p = tool_bins.get(key)
        if p is not None:
            dirs.append(str(Path(p).parent))
    dirs.extend(os.environ.get("PATH", "/usr/bin:/bin").split(":"))
    seen: list[str] = []
    for d in dirs:
        if d and d not in seen:
            seen.append(d)
    return ":".join(seen)


def _make_tests_argv(target: str) -> list[str]:
    """Argv for the parallel upstream suite run (``clean`` excluded).

    The suite target is a bag of independent per-test compiles; it runs
    with a bounded ``-j`` so a serial schedule cannot exceed the
    hang-detection budget under fleet load. ``clean`` is never part of a
    parallel goal list: GNU make may build independent command-line goals
    concurrently, so ``clean tests -j`` could delete files the suite is
    compiling. The verdict is unchanged (suite exit 0, every produced
    program exit 0); only scheduling changes.
    See Note [suite make parallelism].
    """
    make = _resolve_store_bin("/nix/store/*-gnumake-4.4.1/bin", "make")
    if make is None:
        raise SystemExit("error: no gnumake in /nix/store (INV-FFI-004)")
    return [str(make), "-C", "tests", f"-j{_make_jobs()}", target]


def _run_make_tests(*, name: str, src: Path, tool_env: dict[str, str],
                    ghc: Path, path: str, target: str,
                    extra_env: dict[str, str] | None = None) -> dict:
    """Run an upstream ``tests/Makefile`` target; return the raw record."""
    make = _resolve_store_bin("/nix/store/*-gnumake-4.4.1/bin", "make")
    if make is None:
        raise SystemExit("error: no gnumake in /nix/store (INV-FFI-004)")
    env = {"PATH": path, "HC": str(ghc)}
    env.update(tool_env)
    if extra_env:
        env.update(extra_env)
    clean_rec = _run_child([str(make), "-C", "tests", "clean"], cwd=src,
                           timeout=SHORT_TIMEOUT, extra_env=env)
    # Note [suite make parallelism]: upstream alex/happy suites are
    # independent per-test pattern rules (``.PRECIOUS`` per-test outputs,
    # no shared intermediates), so a bounded ``-j`` only reschedules
    # identical work. Serial ``make`` needs ~3ks for alex under fleet
    # load and trips the hang-detection budget; the 2026-11-29 receipt
    # timed out at the old serial budget with 56/81 produced programs
    # all exiting 0. Same target, same verdict, parallel schedule.
    suite_rec = _run_child(_make_tests_argv(target), cwd=src,
                           timeout=TEST_TIMEOUT, extra_env=env)
    suite_rec["clean"] = {
        k: clean_rec[k]
        for k in ("command", "exit_code", "wall_seconds", "timed_out")}
    suite_rec["clean_stderr_tail"] = clean_rec["stderr"][-500:]
    return suite_rec


def _execute_test_binaries(tests_dir: Path, path: str) -> list[dict]:
    """Execute every upstream-built ``*.bin`` test program directly."""
    cases: list[dict] = []
    for prog in sorted(tests_dir.glob("*.bin")):
        rec = _run_child([str(prog)], cwd=tests_dir,
                         timeout=SHORT_TIMEOUT,
                         extra_env={"PATH": path})
        cases.append({
            "name": prog.name,
            "exit_code": rec["exit_code"],
            "timed_out": rec["timed_out"],
            "stdout_sha256": hashlib.sha256(
                rec["stdout"].encode("utf-8")).hexdigest(),
            "stdout_bytes": len(rec["stdout"].encode("utf-8")),
            "stderr_tail": rec["stderr"][-500:]})
    return cases


def _summarize_cases(cases: list[dict]) -> tuple[int, int]:
    passed = sum(1 for c in cases
                 if c["exit_code"] == 0 and not c["timed_out"])
    return passed, len(cases) - passed


def _build_and_test(*, name: str, src: Path, lib_src: Path | None,
                    ghc: Path, ghc_version: str, variant: str,
                    work: Path, path: str,
                    stdlib_deps: list[str],
                    wave1_e2e: bool = False) -> tuple[dict, list[str]]:
    """Build one tool with one variant compiler and run upstream tests.

    With ``wave1_e2e``, a ``BUILT`` record additionally runs the real
    tool binary against a real sdist grammar (``alex``/``happy``) and
    records input/output/stdout SHA-256 in ``wave1_e2e``; an e2e
    failure flips the record to ``BUILD_FAILED`` fail-closed.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    autogen = work / "autogen"
    autogen.mkdir(exist_ok=True)
    out_bin = work / name
    backend_argv = _VARIANT_BACKEND_ARGV.get(variant, ())
    if name == "alex":
        build = _build_alex(src, ghc, out_bin, autogen, path,
                            backend_argv=backend_argv)
        tool_env = {"ALEX": str(out_bin)}
        target = "tests"
    elif name == "happy":
        assert lib_src is not None
        build = _build_happy(src, lib_src, ghc, out_bin, autogen, path,
                             backend_argv=backend_argv)
        tool_env = {"HAPPY": str(out_bin)}
        target = "all"
    else:
        raise SystemExit(f"error: no build recipe for {name}")
    record: dict = {
        "status": "BUILD_FAILED",
        "compiler": {"path": str(ghc), "version": ghc_version,
                     "variant": variant,
                     "backend": VARIANT_BY_KEY.get(variant).backend
                     if variant in VARIANT_BY_KEY else "unknown",
                     "backend_argv": list(backend_argv)},
        "build": {k: build[k] for k in
                  ("command", "exit_code", "wall_seconds", "timed_out")},
        "build_stderr_tail": build["stderr"][-1000:],
        "binary": None, "tests": None, "note": "",
    }
    if build["exit_code"] != 0 or build["timed_out"] or not out_bin.is_file():
        problems.append(f"{name}/{variant}: build failed "
                        f"(exit={build['exit_code']})")
        return record, problems
    binary_sha = _sha256_file(out_bin)
    libs, inspector = _system_libs(out_bin)
    link_problems = _check_system_libs(libs)
    problems.extend(f"{name}/{variant}: {p}" for p in link_problems)
    record["binary"] = {
        "sha256": binary_sha, "ephemeral_scratch": True,
        "system_libs": libs, "system_libs_inspector": inspector,
        "stdlib_deps": stdlib_deps,
        "paths_module": "generated-harness "
        "(cabal-equivalent version+datadir only; upstream sources untouched)",
    }
    make_rec = _run_make_tests(name=name, src=src, tool_env=tool_env,
                               ghc=ghc, path=path, target=target)
    cases = _execute_test_binaries(src / "tests", path)
    # Note [happy error001 golden]: the upstream suite also checks that
    # ``happy`` refuses a bogus grammar (``tests/error001.y``) with
    # byte-identical diagnostics (``error001.stdout``/``error001.stderr``).
    # That refusal is part of the suite verdict, not a kernel probe.
    passed, failed = _summarize_cases(cases)
    clean_rec = make_rec.get("clean", {})
    clean_ok = (clean_rec.get("exit_code") == 0
                and not clean_rec.get("timed_out"))
    make_ok = (make_rec["exit_code"] == 0 and not make_rec["timed_out"]
               and clean_ok)
    if not cases:
        problems.append(f"{name}/{variant}: no test programs produced")
    if not clean_ok:
        problems.append(f"{name}/{variant}: upstream suite make clean "
                        f"failed (exit={clean_rec.get('exit_code')})")
    if not make_ok:
        problems.append(f"{name}/{variant}: upstream suite make failed "
                        f"(exit={make_rec['exit_code']})")
    if failed:
        bad = sorted(c["name"] for c in cases
                     if c["exit_code"] != 0 or c["timed_out"])
        problems.append(f"{name}/{variant}: {failed} test program(s) "
                        f"failed: {', '.join(bad[:5])}")
    record["tests"] = {
        "suite": "upstream-cabal-tests",
        "make": {k: make_rec[k] for k in
                 ("command", "exit_code", "wall_seconds", "timed_out")},
        "make_clean": {k: make_rec["clean"][k] for k in
                       ("command", "exit_code", "wall_seconds",
                        "timed_out")},
        "make_stderr_tail": make_rec["stderr"][-500:],
        "passed": passed, "failed": failed, "total": len(cases),
        "cases": cases,
    }
    record["status"] = ("BUILT" if (make_ok and not failed and cases
                                    and not link_problems)
                        else "BUILD_FAILED")
    record["note"] = (
        f"Real upstream {name} built from sdist with {variant} compiler; "
        f"upstream tests/Makefile ran end to end "
        f"(generate -> {variant}-ghc -> execute).")
    if record["status"] == "BUILT" and wave1_e2e:
        e2e_input, origin = _wave1_e2e_inputs(
            name, src, work / "e2e-input")
        e2e, e2e_problems = _run_wave1_e2e(
            tool=name, binary=out_bin, input_file=e2e_input,
            origin=origin, work=work / "e2e", path=path)
        if e2e is None:
            problems.extend(f"{name}/{variant}: {p}"
                            for p in e2e_problems)
            record["status"] = "BUILD_FAILED"
            record["note"] += " Wave 1 e2e CLI check failed (fail closed)."
        else:
            record["wave1_e2e"] = e2e
            record["note"] += (
                f" Wave 1 e2e: {e2e['input_file']} -> "
                f"{e2e['output_file']} exit 0.")
    return record, problems


def _build_jar_tool(name: str, src: Path, lib_src: Path | None,
                    jar_compiler: Path, out_jar: Path, autogen: Path,
                    path: str) -> dict:
    """Compile one real upstream tool to ``.jar`` with the JVM driver.

    Ghc-style invocation mirroring the native recipes' include paths,
    stanza extensions, and harness ``Paths_*`` modules, but producing
    ``<tool>.jar`` via ``<jar-compiler> -O2 ... -o <tool>.jar`` (no
    ``--make``/``-rtsopts``: the JVM driver does not speak them, and
    ``happy``'s native-only ``unlit`` resolution is not applicable).
    A driver refusal is returned as-is (fail closed by the caller).
    """
    if name == "alex":
        _write_paths_module(autogen / "Paths_alex.hs", "Paths_alex",
                            (3, 5, 4, 0), src / "data")
        argv = [str(jar_compiler), "-O2",
                f"-i{src / 'src'}", f"-i{autogen}",
                "-XHaskell2010", "-XDeriveFunctor", "-XPatternSynonyms",
                "-XScopedTypeVariables", "-XTupleSections",
                str(src / "src" / "Main.hs"), "-o", str(out_jar)]
    elif name == "happy":
        assert lib_src is not None
        _write_paths_module(autogen / "Paths_happy.hs", "Paths_happy",
                            (2, 1, 7), None)
        happy_paths = autogen / "Happy"
        happy_paths.mkdir(parents=True, exist_ok=True)
        _write_paths_module(happy_paths / "Paths.hs", "Happy.Paths",
                            (2, 1, 7), lib_src / "data")
        incs = ([f"-i{src / 'app'}"]
                + [f"-i{lib_src / d}"
                   for d in ("grammar/src", "frontend/src", "tabular/src",
                             "backend-lalr/src", "backend-glr/src")])
        argv = [str(jar_compiler), "-O2", *incs, f"-i{autogen}",
                "-XHaskell98", "-XCPP", "-XMagicHash", "-XFlexibleContexts",
                "-XNamedFieldPuns", "-XPatternGuards",
                str(src / "app" / "Main.lhs"), "-o", str(out_jar)]
    elif name == "hscolour":
        cabal_name, main_is, lang_flag = _cabal_exe_info(src)
        ext_flags, cpp_flags = _cabal_exe_extra_flags(src)
        argv = [str(jar_compiler), "-O2", f"-i{src}", f"-i{autogen}",
                lang_flag, *ext_flags, *cpp_flags,
                str(src / main_is), "-o", str(out_jar)]
        rec = _run_child(argv, cwd=src, timeout=COMPILE_TIMEOUT,
                         extra_env={"PATH": path})
        rec["cabal_file"] = cabal_name
        rec["main_is"] = main_is
        rec["stanza_ext_flags"] = ext_flags
        rec["stanza_cpp_flags"] = cpp_flags
        return rec
    else:
        raise SystemExit(f"error: no jar build recipe for {name}")
    return _run_child(argv, cwd=src, timeout=COMPILE_TIMEOUT,
                      extra_env={"PATH": path})


def _build_and_test_jar(*, name: str, src: Path, lib_src: Path | None,
                        jar_compiler: Path, jar_version: str, java: str,
                        work: Path, path: str) -> tuple[dict, list[str]]:
    """Build one tool to ``.jar``; run real ``java -jar`` CLI checks.

    Evidence is the live ``--version`` probe plus the Wave 1 e2e
    generation (always run for the jar leg: it is the CLI evidence),
    executed as ``java -jar <tool>.jar``. The upstream
    ``tests/Makefile`` suite needs a native binary plus a native
    ``HC``, so it is not run here; ``tests`` stays ``None`` and the
    note says so. Any failure flips the record to ``BUILD_FAILED``.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    autogen = work / "autogen"
    autogen.mkdir(exist_ok=True)
    out_jar = work / f"{name}.jar"
    build = _build_jar_tool(name, src, lib_src, jar_compiler, out_jar,
                            autogen, path)
    launcher = (java, "-jar")
    record: dict = {
        "status": "BUILD_FAILED",
        "compiler": {"path": str(jar_compiler), "version": jar_version,
                     "variant": "temurin-jar",
                     "backend": VARIANT_BY_KEY["temurin-jar"].backend,
                     "backend_argv": [], "jar_compiler": True,
                     "java": java},
        "build": {k: build[k] for k in
                  ("command", "exit_code", "wall_seconds", "timed_out")},
        "build_stderr_tail": build["stderr"][-1000:],
        "binary": None, "tests": None, "functional": None, "note": "",
    }
    if build["exit_code"] != 0 or build["timed_out"] or not out_jar.is_file():
        problems.append(f"{name}/temurin-jar: jar build failed "
                        f"(exit={build['exit_code']})")
        record["note"] = (f"Real upstream {name} jar build with the JVM "
                          "compiler driver failed (fail closed).")
        return record, problems
    record["binary"] = {"sha256": _sha256_file(out_jar),
                        "ephemeral_scratch": True, "jar": True}
    ver = _run_child([java, "-jar", str(out_jar), "--version"],
                     cwd=work, timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path})
    ver_text = (ver["stdout"] + ver["stderr"]).strip()
    record["version"] = {
        "command": ver["command"], "exit_code": ver["exit_code"],
        "timed_out": ver["timed_out"], "wall_seconds": ver["wall_seconds"],
        "stdout_sha256": hashlib.sha256(
            ver["stdout"].encode("utf-8")).hexdigest(),
        "stdout_bytes": len(ver["stdout"].encode("utf-8"))}
    if ver["exit_code"] != 0 or ver["timed_out"] or not ver_text:
        problems.append(f"{name}/temurin-jar: java -jar --version failed "
                        f"(exit={ver['exit_code']})")
        record["note"] = (f"Real upstream {name}.jar built but its "
                          "java -jar --version check failed (fail closed).")
        return record, problems
    record["functional"] = {
        "binary": str(out_jar), "binary_sha256": record["binary"]["sha256"],
        "version": ver_text,
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")}}
    if name == "hscolour":
        functional, fproblems = _check_hscolour(
            out_jar, work / "functional", path, prefix=launcher)
        problems.extend(f"{name}/temurin-jar: {p}" for p in fproblems)
        record["functional"] = functional
        if fproblems:
            record["note"] = (f"Real upstream {name}.jar built but its "
                              "java -jar functional check failed.")
            return record, problems
    e2e_input, origin = _wave1_e2e_inputs(name, src, work / "e2e-input")
    e2e, e2e_problems = _run_wave1_e2e(
        tool=name, binary=out_jar, input_file=e2e_input, origin=origin,
        work=work / "e2e", path=path, launcher=launcher)
    if e2e is None:
        problems.extend(f"{name}/temurin-jar: {p}" for p in e2e_problems)
        record["note"] = (f"Real upstream {name}.jar built but its "
                          "java -jar e2e CLI check failed (fail closed).")
        return record, problems
    record["wave1_e2e"] = e2e
    record["status"] = "BUILT"
    record["note"] = (
        f"Real upstream {name} compiled to {name}.jar with the JVM "
        f"compiler driver; java -jar --version and Wave 1 e2e "
        f"({e2e['input_file']} -> {e2e['output_file']}) ran end to end. "
        "Upstream tests/Makefile not run (needs a native binary/HC).")
    return record, problems


def _apply_jar_stock_comparison(*, name: str, entry: dict, src: Path,
                                scratch: Path, path: str,
                                problems: list[str]) -> None:
    """Compare a BUILT jar record's stdout against ``stock`` (INV-TEST-004).

    Runs the stock binary's ``--version`` and (when stock ran without
    ``--wave1-e2e``) its e2e generation now, then requires byte-identical
    stdout SHA-256 for both probes. No stock baseline or any mismatch
    flips the jar record to ``BUILD_FAILED`` fail-closed.
    """
    jar_rec = entry.get("variants", {}).get("temurin-jar")
    if not isinstance(jar_rec, dict) or jar_rec.get("status") != "BUILT":
        return
    stock_rec = entry.get("variants", {}).get("stock")
    stock_bin = scratch / f"work-{name}-stock" / name
    comparison: dict = {"status": "NO_STOCK_BASELINE",
                        "version_stdout_match": None,
                        "e2e_stdout_match": None}
    jar_rec["stock_comparison"] = comparison
    if (not isinstance(stock_rec, dict)
            or stock_rec.get("status") != "BUILT"
            or not stock_bin.is_file()):
        problems.append(f"{name}/temurin-jar: no stock baseline for "
                        "INV-TEST-004 stdout comparison (fail closed)")
        jar_rec["status"] = "BUILD_FAILED"
        jar_rec["note"] += " Stock stdout comparison unavailable."
        return
    stock_e2e = stock_rec.get("wave1_e2e")
    if not isinstance(stock_e2e, dict):
        e2e_input, origin = _wave1_e2e_inputs(
            name, src, scratch / f"work-{name}-stock" / "e2e-input")
        stock_e2e, e2e_problems = _run_wave1_e2e(
            tool=name, binary=stock_bin, input_file=e2e_input,
            origin=origin,
            work=scratch / f"work-{name}-stock" / "e2e", path=path)
        if stock_e2e is None:
            problems.extend(f"{name}/stock: {p}" for p in e2e_problems)
            jar_rec["status"] = "BUILD_FAILED"
            jar_rec["note"] += " Stock e2e baseline failed."
            return
        stock_rec["wave1_e2e"] = stock_e2e
    stock_ver = _run_child([str(stock_bin), "--version"],
                           cwd=stock_bin.parent, timeout=SHORT_TIMEOUT,
                           extra_env={"PATH": path})
    stock_ver_sha = hashlib.sha256(
        stock_ver["stdout"].encode("utf-8")).hexdigest()
    jar_e2e = jar_rec.get("wave1_e2e") or {}
    comparison["version_stdout_match"] = (
        stock_ver["exit_code"] == 0
        and jar_rec.get("version", {}).get("stdout_sha256") == stock_ver_sha)
    comparison["e2e_stdout_match"] = (
        jar_e2e.get("stdout_sha256") == stock_e2e.get("stdout_sha256"))
    comparison["e2e_output_match"] = (
        jar_e2e.get("output_sha256") == stock_e2e.get("output_sha256"))
    comparison["stock_binary_sha256"] = _sha256_file(stock_bin)
    if comparison["version_stdout_match"] and comparison["e2e_stdout_match"]:
        comparison["status"] = "MATCH"
        jar_rec["note"] += (" Stock comparison: --version and e2e stdout "
                            "byte-identical to stock.")
        return
    comparison["status"] = "MISMATCH"
    problems.append(f"{name}/temurin-jar: stdout differs from stock "
                    "(INV-TEST-004; fail closed)")
    jar_rec["status"] = "BUILD_FAILED"
    jar_rec["note"] += " Stock stdout comparison mismatched (fail closed)."


#: ShellCheck functional corpus: filename -> (script text, expected codes).
#: Each case runs the REAL nix-built ``shellcheck`` binary; expectations
#: are black-box diagnostic-code sets, not reimplementation probes.
SHELLCHECK_CORPUS: tuple[tuple[str, str, frozenset[str]], ...] = (
    ("args.sh",
     "#!/bin/sh\nfor f in $@; do\necho $f\ndone\n",
     frozenset({"SC2086"})),
    ("legacy.sh",
     "#!/bin/sh\nx=`ls`\necho $x\n",
     frozenset({"SC2006", "SC2086"})),
    ("unused.sh",
     "#!/bin/sh\nunused=1\necho hi\n",
     frozenset({"SC2034"})),
    ("cd.sh",
     "#!/bin/sh\ncd /tmp\necho done\n",
     frozenset({"SC2164"})),
    ("clean.sh",
     '#!/bin/sh\nset -eu\nx="hi"\nprintf "%s\\n" "$x"\n',
     frozenset()),
    ("syntax.sh",
     "#!/bin/sh\necho \"unterminated\n",
     frozenset({"SC1073"})),
)


def _parse_shellcheck_codes(text: str) -> frozenset[str]:
    """Diagnostic codes from ``shellcheck -f json`` output.

    Pinned ShellCheck 0.11.0 emits a top-level JSON **array** of comment
    objects with numeric ``code`` fields (``[{"code": 2086, ...}]``);
    a harvesting defect once assumed a ``{"comments": [...]}`` object
    with pre-prefixed string codes and failed every corpus case closed
    (``unexpected-json-shape``). Codes normalize to ``SC####`` strings.
    Anything else fails closed with ``ValueError``.
    """
    payload = json.loads(text)
    if not isinstance(payload, list):
        raise ValueError("unexpected-json-shape: top level is not an array")
    codes: set[str] = set()
    for comment in payload:
        if not isinstance(comment, dict) or "code" not in comment:
            raise ValueError("unexpected-json-shape: comment without code")
        code = comment["code"]
        if isinstance(code, int):
            codes.add(f"SC{code}")
        elif isinstance(code, str) and re.fullmatch(r"(SC)?\d+", code):
            codes.add(code if code.startswith("SC") else f"SC{code}")
        else:
            raise ValueError(f"unexpected-json-shape: bad code {code!r}")
    return frozenset(codes)


def _discover_shellcheck() -> tuple[Path | None, dict]:
    """Locate a real ShellCheck 0.11.0 binary, store-only (``INV-FFI-004``).

    Discovery order: (1) the realized store binary
    ``*-ShellCheck-0.11.0/bin/shellcheck`` under the store root
    (``NIX_STORE_DIR`` honored via ``_store_glob``); (2) a
    ``shellcheck`` on ``PATH`` whose resolved target lies under the
    store root (e.g. a Nix profile symlink staged by
    ``nixpkgs#shellcheck`` in a dev shell). A non-store ``PATH``
    candidate is recorded as refused, never executed. Returns
    ``(binary_or_None, info)``; ``info`` records every route
    attempted so an absent binary stays an honest
    ``MISSING_OFFLINE_SOURCE`` (e.g. on ``x86_64-linux-9`` where
    0.11.0 may not be pre-realized) instead of a guessed path.
    """
    root = str(_store_root()).rstrip("/")
    pattern = f"{root}/*-ShellCheck-0.11.0/bin/shellcheck"
    info: dict = {"discovery": None,
                  "store_globs_attempted": [pattern],
                  "path_candidate": None,
                  "path_store_resolved": False}
    hits = sorted(p for p in _store_glob(pattern) if Path(p).is_file())
    if hits:
        info["discovery"] = "nix-store"
        return Path(hits[0]).resolve(), info
    candidate = shutil.which("shellcheck")
    if candidate is not None:
        info["path_candidate"] = candidate
        resolved_root = _store_root().resolve()
        resolved = Path(candidate).resolve()
        if str(resolved).startswith(str(resolved_root) + "/") \
                and resolved.is_file():
            info["path_store_resolved"] = True
            info["discovery"] = "path-store-resolved"
            return resolved, info
    return None, info


def _shellcheck_required(selected: tuple[str, ...] | None,
                         *, wave1_e2e: bool = False,
                         require_shellcheck: bool = False) -> bool:
    """Whether an absent ShellCheck must fail the run.

    ShellCheck is not a Wave 1 tool (``WAVE1_TOOLS`` is
    ``alex``/``happy``/``hscolour``): a Wave 1 selection
    (``--variant wave1``) or a ``--wave1-e2e`` run records honest
    ``MISSING_OFFLINE_SOURCE`` for ShellCheck without failing the
    Wave 1 gate. An explicit ``--require-shellcheck`` always
    requires it, as does any non-Wave-1 selection (including the
    historical default of every variant).
    """
    if require_shellcheck:
        return True
    if wave1_e2e:
        return False
    if selected is not None and set(selected) == set(WAVE1_VARIANTS):
        return False
    return True


def _check_shellcheck(binary: Path, work: Path, path: str) -> tuple[dict, list[str]]:
    """Run live functional checks with the real store ``shellcheck``."""
    problems: list[str] = []
    corpus_dir = work / "corpus"
    corpus_dir.mkdir(parents=True, exist_ok=True)
    for fname, text, _codes in SHELLCHECK_CORPUS:
        (corpus_dir / fname).write_text(text, encoding="utf-8")
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    version = (ver["stdout"] + ver["stderr"]).strip()
    cases: list[dict] = []
    for fname, _text, expected in SHELLCHECK_CORPUS:
        rec = _run_child([str(binary), "-f", "json", fname],
                         cwd=corpus_dir, timeout=SHORT_TIMEOUT,
                         extra_env={"PATH": path})
        codes: frozenset[str] | None = None
        parse_error: str | None = None
        try:
            codes = _parse_shellcheck_codes(rec["stdout"])
        except (json.JSONDecodeError, ValueError) as exc:
            parse_error = f"json-parse-failed: {exc}" if isinstance(
                exc, json.JSONDecodeError) else str(exc)
        if parse_error is not None:
            problems.append(f"ShellCheck/{fname}: {parse_error}")
            ok = False
        else:
            assert codes is not None
            ok = (expected <= codes) and (rec["exit_code"] in (0, 1))
            if not ok:
                problems.append(
                    f"ShellCheck/{fname}: codes {sorted(codes)} "
                    f"missing {sorted(expected - codes)} "
                    f"(exit={rec['exit_code']})")
        cases.append({"name": fname, "exit_code": rec["exit_code"],
                      "timed_out": rec["timed_out"],
                      "codes": sorted(codes) if codes is not None else [],
                      "expected_subset": sorted(expected),
                      "stdout_sha256": hashlib.sha256(
                          rec["stdout"].encode("utf-8")).hexdigest(),
                      "pass": ok and parse_error is None})
    passed = sum(1 for c in cases if c["pass"])
    failed = len(cases) - passed
    if "version: 0.11.0" not in version:
        problems.append(f"ShellCheck: unexpected version: {version!r}")
    libs, inspector = _system_libs(binary)
    problems.extend(f"ShellCheck: {p}" for p in _check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version,
        "system_libs": libs, "system_libs_inspector": inspector,
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "passed": passed, "failed": failed, "total": len(cases),
        "cases": cases,
    }
    return functional, problems


def _blocked_jvm(java_bin: str | None, java_version: str,
                 jar_compiler: str | None = None) -> dict:
    root = str(_store_root()).rstrip("/")
    attempted = [f"{root}/*ghc*jar*", f"{root}/*ghc-on-jvm*",
                 f"{root}/*ghc-jvm-compiler*"]
    globs = sorted(
        p for hits in (_store_glob(pat) for pat in attempted)
        for p in hits
        if not p.endswith(".drv"))
    candidates = [str(ROOT / rel) for rel in JAR_COMPILER_CANDIDATES]
    return {
        "status": "BLOCKED_JVM_COMPILER",
        "compiler": None,
        "reason": "no live JVM compiler resolves via --jar-compiler / "
                  f"{JAR_COMPILER_ENV} / .build/install/bin/"
                  f"{JAR_COMPILER_BINARY} / native-cli / PATH and no "
                  f"JVM-hosted 9.14 artifact in {root}; genuinely "
                  "absent, never synthesized",
        "jvm_present": {"java": java_bin, "version": java_version},
        "jar_compiler_attempted": [jar_compiler or f"${JAR_COMPILER_ENV}"]
        + candidates + [JAR_COMPILER_BINARY],
        "store_globs_attempted": attempted,
        "store_glob_hits": globs,
    }


def collect_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   scratch: Path,
                   host: str = HOST_LOCAL,
                   selected: tuple[str, ...] | None = None,
                   wave1_e2e: bool = False,
                   ghc_overrides: dict[str, str] | None = None,
                   require_shellcheck: bool = False,
                   jar_compiler: str | None = None
                   ) -> tuple[dict, list[str]]:
    """Build every available tool per selected variant; assemble the receipt.

    ``selected`` is canonical variant keys (see
    ``_parse_variant_selection``); ``None`` keeps every variant in
    ``VARIANTS``. Native roles resolve their pinned store compiler;
    ``temurin-jar`` resolves a live JVM jar driver (``jar_compiler``
    argument > env > in-tree > PATH) and builds via ``java -jar``,
    or is recorded honestly ``BLOCKED_JVM_COMPILER`` when absent.
    """
    host = _normalize_host(host)
    wanted = tuple(selected) if selected else VARIANTS
    problems: list[str] = []
    try:
        pins = _parse_pins(PINS_FILE)
    except (OSError, ValueError) as exc:
        return {}, [f"pin parse failed: {exc}"]
    if tarball_dir is None or not tarball_dir.is_dir():
        problems.append("offline tarball dir missing: "
                        "ghc-hackage-offline-tarballs not realized")
    tool_bins = {
        "make": _resolve_store_bin("/nix/store/*-gnumake-*/bin", "make"),
        "diff": _resolve_store_bin("/nix/store/*-diffutils-*/bin", "diff"),
        "sed": _resolve_store_bin("/nix/store/*-gnused-*/bin", "sed"),
        "coreutils": _resolve_store_bin("/nix/store/*-coreutils-*/bin",
                                        "rm"),
        "cc": _resolve_store_cc(),
    }
    problems.extend(_missing_helpers(tool_bins))
    path = _tool_path(tool_bins)
    compilers: dict[str, dict] = {}
    for role in wanted:
        if role not in NATIVE_ROLES:
            continue
        try:
            override = ((ghc_overrides or {}).get(role)
                        if (ghc_overrides or {}).get(role) is not None
                        else (stock_ghc if role == "stock"
                              else oracle_ghc
                              if role == "stock-stable-ghc"
                              else None))
            ghc, version = _resolve_compiler(role, override)
            compilers[role] = {"path": ghc, "version": version}
        except (SystemExit, OSError) as exc:
            # Note [missing oracle manifest]: sparse checkouts may lack
            # ``artifacts/native-ghc/manifest.json``; like the dry-run
            # path, record an honest ``BLOCKED_COMPILER`` instead of
            # letting ``FileNotFoundError`` escape as a traceback.
            problems.append(f"{role}: {exc}")
    java = shutil.which("java")
    java_version = ""
    if java is not None:
        rec = _run_child([java, "-version"], cwd=ROOT,
                         timeout=SHORT_TIMEOUT)
        java_version = (rec["stdout"] + rec["stderr"]).strip().splitlines()
        java_version = java_version[0] if java_version else ""
    # Live jar driver for temurin-jar: set-but-unresolvable or a broken
    # --version is a named problem (fail closed); genuinely absent (or
    # no java to run its jars) leaves jar_info None -> BLOCKED records.
    jar_info: dict | None = None
    if "temurin-jar" in wanted:
        try:
            resolved_jar = _resolve_jar_compiler(jar_compiler)
        except SystemExit as exc:
            problems.append(str(exc))
            resolved_jar = None
        if resolved_jar is not None and java is None:
            problems.append("temurin-jar: java missing; cannot run "
                            "java -jar (fail closed)")
        elif resolved_jar is not None:
            try:
                jar_info = {"path": resolved_jar,
                            "version": _jar_compiler_version(resolved_jar),
                            "java": java}
            except SystemExit as exc:
                problems.append(str(exc))

    sources: dict[str, dict] = {}
    unpacked: dict[str, Path] = {}
    if tarball_dir is not None and tarball_dir.is_dir():
        for spec in TOOLS:
            name = spec["tarball"]
            if name is None:
                continue
            tb = tarball_dir / name
            origin = "tarball-dir"
            if not tb.is_file():
                fallback = _store_tarball_fallback(name)
                if fallback is not None:
                    tb = fallback
                    origin = "nix-store-fallback"
            stem = name[: -len(".tar.gz")]
            pin = pins.get(stem)
            if pin is None:
                problems.append(f"{spec['name']}: no pin for {stem}")
                sources[spec["name"]] = {
                    "status": "CORRUPT", "reason": f"no pin for {stem}"}
                continue
            if not tb.is_file():
                problems.append(f"{spec['name']}: tarball absent: {name}")
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "store_tarball": str(tb), "reason": "absent offline",
                    "tarball_dir_glob": f"{stem}.tar.gz"}
                continue
            digest = _sha256_file(tb)
            if digest != pin["sha256"]:
                problems.append(
                    f"{spec['name']}: SHA-256 mismatch for {name}: "
                    f"got {digest}, pinned {pin['sha256']}")
                sources[spec["name"]] = {
                    "status": "CORRUPT", "store_tarball": str(tb),
                    "sha256": digest,
                    "reason": "digest mismatch; refused (fail closed)"}
                continue
            try:
                dest = scratch / f"src-{stem}"
                dest.mkdir(parents=True, exist_ok=True)
                top = _safe_unpack(tb, dest)
            except (ValueError, tarfile.TarError, OSError) as exc:
                problems.append(f"{spec['name']}: unpack refused: {exc}")
                sources[spec["name"]] = {
                    "status": "CORRUPT", "store_tarball": str(tb),
                    "sha256": digest,
                    "reason": f"unpack refused (fail closed): {exc}"}
                continue
            sources[spec["name"]] = {
                "status": "VERIFIED",
                "store_tarball": str(tb), "sha256": digest,
                "nix_sha256_base32": pin["nix_sha256"],
                "url": pin["url"], "provenance": "pinned-nix",
                "origin": origin,
                "unpacked_top": top.name}
            unpacked[spec["name"]] = top
        lib_tb = (tarball_dir / HAPPY_LIB_TARBALL) if tarball_dir else None
        if lib_tb is not None and lib_tb.is_file():
            stem = HAPPY_LIB_TARBALL[: -len(".tar.gz")]
            pin = pins.get(stem)
            digest = _sha256_file(lib_tb)
            if pin is not None and digest == pin["sha256"]:
                dest = scratch / f"src-{stem}"
                dest.mkdir(parents=True, exist_ok=True)
                try:
                    unpacked["happy-lib"] = _safe_unpack(lib_tb, dest)
                    sources["happy-lib"] = {
                        "status": "VERIFIED",
                        "store_tarball": str(lib_tb), "sha256": digest,
                        "nix_sha256_base32": pin["nix_sha256"],
                        "url": pin["url"], "provenance": "pinned-nix",
                        "unpacked_top": unpacked["happy-lib"].name}
                except (ValueError, tarfile.TarError, OSError) as exc:
                    problems.append(f"happy-lib: unpack refused: {exc}")
                    sources["happy-lib"] = {
                        "status": "CORRUPT", "reason": str(exc)}
            else:
                problems.append("happy-lib: digest mismatch or missing pin")
                sources["happy-lib"] = {"status": "CORRUPT",
                                        "reason": "digest mismatch"}

    stdlib_deps = {
        "alex": ["base >= 4.9", "array", "containers", "directory"],
        "happy": ["base >= 4.9", "array", "containers >= 0.4.2",
                  "mtl >= 2.2.1", "happy-lib == 2.1.7"],
    }
    tools: dict[str, dict] = {}
    for spec in TOOLS:
        tname = spec["name"]
        entry: dict = {"name": tname, "package": spec["package"],
                       "version": spec["version"], "variants": {}}
        if tname in ("alex", "happy"):
            src_rec = sources.get(tname, {"status": "MISSING_OFFLINE_SOURCE",
                                          "reason": "no offline tarball dir"})
            entry["kind"] = "real-upstream-build"
            entry["source"] = src_rec
            if (src_rec.get("status") == "VERIFIED"
                    and tname in unpacked):
                entry["suite"] = _describe_suite(unpacked[tname], tname)
            for variant in wanted:
                if variant == "temurin-jar":
                    if jar_info is None:
                        entry["variants"][variant] = _blocked_jvm(
                            java, java_version, jar_compiler)
                    elif (src_rec.get("status") != "VERIFIED"
                          or tname not in unpacked):
                        entry["variants"][variant] = {
                            "status": "MISSING_OFFLINE_SOURCE",
                            "reason": src_rec.get(
                                "reason", "source not verified")}
                    elif tname == "happy" and (
                            "happy-lib" not in unpacked
                            or sources.get("happy-lib", {}).get("status")
                            != "VERIFIED"):
                        entry["variants"][variant] = {
                            "status": "MISSING_OFFLINE_SOURCE",
                            "reason": "happy-lib source not verified offline"}
                    else:
                        jrec, jproblems = _build_and_test_jar(
                            name=tname, src=unpacked[tname],
                            lib_src=unpacked.get("happy-lib"),
                            jar_compiler=jar_info["path"],
                            jar_version=jar_info["version"],
                            java=jar_info["java"],
                            work=scratch / f"work-{tname}-temurin-jar",
                            path=path)
                        problems.extend(jproblems)
                        entry["variants"][variant] = jrec
                    continue
                if variant not in NATIVE_ROLES:
                    entry["variants"][variant] = {
                        "status": "BLOCKED_COMPILER",
                        "reason": f"{variant} not implemented in "
                                  "flagship-tools slice"}
                    problems.append(
                        f"{tname}/{variant}: variant not implemented")
                    continue
                if (src_rec.get("status") != "VERIFIED"
                        or variant not in compilers):
                    if variant not in compilers:
                        entry["variants"][variant] = {
                            "status": "BLOCKED_COMPILER",
                            "reason": f"{variant} compiler unavailable"}
                    else:
                        entry["variants"][variant] = {
                            "status": "MISSING_OFFLINE_SOURCE",
                            "reason": src_rec.get("reason",
                                                  "source not verified")}
                    continue
                if tname == "happy" and ("happy-lib" not in unpacked
                                        or sources.get(
                                            "happy-lib", {}).get("status")
                                        != "VERIFIED"):
                    entry["variants"][variant] = {
                        "status": "MISSING_OFFLINE_SOURCE",
                        "reason": "happy-lib source not verified offline"}
                    continue
                ghc = compilers[variant]["path"]
                rec, bproblems = _build_and_test(
                    name=tname, src=unpacked[tname],
                    lib_src=unpacked.get("happy-lib"),
                    ghc=ghc,
                    ghc_version=compilers[variant]["version"],
                    variant=variant, work=scratch / f"work-{tname}-{variant}",
                    path=path, stdlib_deps=stdlib_deps[tname],
                    wave1_e2e=wave1_e2e)
                problems.extend(bproblems)
                entry["variants"][variant] = rec
            # Note [cross-variant stdout agreement]: the same upstream
            # test programs must print byte-identical stdout under every
            # selected native compiler (``stock`` vs ``stock-stable-ghc``
            # historically; now also ``ghc-ng-ncg``/``ghc-ng-llvm``);
            # a divergence is a real difference.
            built = {v: r for v, r in entry["variants"].items()
                     if v in NATIVE_ROLES and isinstance(r, dict)
                     and r.get("status") == "BUILT"}
            if len(built) >= 2:
                maps = {v: {c["name"]: c["stdout_sha256"]
                            for c in r["tests"]["cases"]}
                        for v, r in built.items()}
                first = next(iter(maps.values()))
                if all(m == first for m in maps.values()):
                    entry["cross_variant_stdout_match"] = True
                else:
                    names = sorted({k for m in maps.values() for k in m})
                    diff = sorted(
                        k for k in names
                        if any(m.get(k) != first.get(k)
                               for m in maps.values()))
                    problems.append(
                        f"{tname}: cross-variant stdout differs: "
                        f"{', '.join(diff[:5])}")
                    entry["cross_variant_stdout_match"] = False
            else:
                # Note [cross-variant stdout agreement]: with fewer than
                # two built native variants, comparability itself is
                # absent; record ``False`` (never omit the key) so the
                # triad asserts a verdict instead of raising ``KeyError``.
                entry["cross_variant_stdout_match"] = False
            if tname in unpacked:
                _apply_jar_stock_comparison(
                    name=tname, entry=entry, src=unpacked[tname],
                    scratch=scratch, path=path, problems=problems)
        elif tname == "ShellCheck":
            entry["kind"] = "prebuilt-store-binary"
            binary, discovery = _discover_shellcheck()
            entry["source"] = {
                "status": "MISSING_OFFLINE_SOURCE",
                "reason": "no ShellCheck sdist in offline tarball dir; "
                          "rebuild from source not possible offline",
                "tarball_dir_glob": "ShellCheck-*.tar.gz",
                "discovery": discovery,
            }
            shellcheck_is_required = _shellcheck_required(
                selected, wave1_e2e=wave1_e2e,
                require_shellcheck=require_shellcheck)
            native_wanted = [v for v in wanted if v in NATIVE_ROLES]
            if binary is None:
                if shellcheck_is_required:
                    problems.append(
                        "ShellCheck: no 0.11.0 binary in "
                        f"{_store_root()}")
                # Not required (Wave 1 gate): honest
                # ``MISSING_OFFLINE_SOURCE`` only, never a problem.
                entry["functional"] = None
                for variant in native_wanted:
                    entry["variants"][variant] = {
                        "status": "MISSING_OFFLINE_SOURCE",
                        "reason": "no source offline; no prebuilt binary"}
            else:
                functional, fproblems = _check_shellcheck(
                    binary, scratch / "work-shellcheck", path)
                problems.extend(fproblems)
                entry["functional"] = functional
                ok = (functional["failed"] == 0 and not fproblems)
                for variant in native_wanted:
                    entry["variants"][variant] = {
                        "status": ("PREBUILT_VERIFIED"
                                   if ok else "PREBUILT_FAILED"),
                        "shared_binary": True,
                        "note": "Same nix-built 0.11.0 binary "
                                "(hash-verified); cannot rebuild per "
                                "variant without offline source. "
                                "Functional checks ran live.",
                        "functional_ref": True,
                    }
                    if not ok:
                        problems.append(
                            f"ShellCheck/{variant}: functional checks failed")
            for variant in wanted:
                if variant == "temurin-jar":
                    if jar_info is None:
                        entry["variants"][variant] = _blocked_jvm(
                            java, java_version, jar_compiler)
                    else:
                        # No ShellCheck sdist offline to jar-compile;
                        # the prebuilt binary is native, never relabeled.
                        entry["variants"][variant] = {
                            "status": "MISSING_OFFLINE_SOURCE",
                            "reason": "no ShellCheck sdist offline to "
                                      "compile with the jar compiler; "
                                      "prebuilt binary is native"}
                elif variant not in NATIVE_ROLES:
                    entry["variants"][variant] = {
                        "status": "BLOCKED_COMPILER",
                        "reason": f"{variant} not implemented in "
                                  "flagship-tools slice"}
                    problems.append(
                        f"ShellCheck/{variant}: variant not implemented")
        elif tname == "hscolour":
            src_rec = sources.get(
                tname, {"status": "MISSING_OFFLINE_SOURCE",
                        "reason": "no offline tarball dir"})
            store_root = str(_store_root()).rstrip("/")
            exe_hits = sorted(
                p for p in _store_glob(f"{store_root}/*/bin/hscolour")
                if Path(p).is_file())
            lib_hits = sorted(
                p for p in _store_glob(f"{store_root}/*hscolour*")
                if not p.endswith(".drv"))
            if (src_rec.get("status") == "VERIFIED"
                    and tname in unpacked):
                entry["kind"] = "real-upstream-build"
                entry["source"] = src_rec
                entry["suite"] = _describe_suite(unpacked[tname], tname)
                for variant in wanted:
                    if variant == "temurin-jar":
                        if jar_info is None:
                            entry["variants"][variant] = _blocked_jvm(
                                java, java_version, jar_compiler)
                        else:
                            jrec, jproblems = _build_and_test_jar(
                                name=tname, src=unpacked[tname],
                                lib_src=None,
                                jar_compiler=jar_info["path"],
                                jar_version=jar_info["version"],
                                java=jar_info["java"],
                                work=scratch / f"work-{tname}-temurin-jar",
                                path=path)
                            problems.extend(jproblems)
                            entry["variants"][variant] = jrec
                        continue
                    if variant not in NATIVE_ROLES:
                        entry["variants"][variant] = {
                            "status": "BLOCKED_COMPILER",
                            "reason": f"{variant} not implemented in "
                                      "flagship-tools slice"}
                        problems.append(
                            f"{tname}/{variant}: variant not implemented")
                        continue
                    if variant not in compilers:
                        entry["variants"][variant] = {
                            "status": "BLOCKED_COMPILER",
                            "reason": f"{variant} compiler unavailable"}
                        continue
                    ghc = compilers[variant]["path"]
                    work = scratch / f"work-{tname}-{variant}"
                    work.mkdir(parents=True, exist_ok=True)
                    autogen = work / "autogen"
                    autogen.mkdir(exist_ok=True)
                    out_bin = work / tname
                    build = _build_hscolour(
                        unpacked[tname], ghc, out_bin, autogen, path,
                        backend_argv=_VARIANT_BACKEND_ARGV.get(variant, ()))
                    record: dict = {
                        "status": "BUILD_FAILED",
                        "compiler": {
                            "path": str(ghc),
                            "version": compilers[variant]["version"],
                            "variant": variant,
                            "backend": VARIANT_BY_KEY[variant].backend,
                            "backend_argv": list(
                                _VARIANT_BACKEND_ARGV.get(variant, ()))},
                        "build": {k: build[k] for k in
                                  ("command", "exit_code", "wall_seconds",
                                   "timed_out")},
                        "build_stderr_tail": build["stderr"][-1000:],
                        "binary": None, "functional": None, "note": "",
                    }
                    ok = (build["exit_code"] == 0
                          and not build["timed_out"]
                          and out_bin.is_file())
                    if not ok:
                        problems.append(
                            f"{tname}/{variant}: build failed "
                            f"(exit={build['exit_code']})")
                        record["note"] = (
                            f"Real upstream {tname} build failed with "
                            f"{variant} compiler.")
                        entry["variants"][variant] = record
                        continue
                    record["binary"] = {
                        "sha256": _sha256_file(out_bin),
                        "ephemeral_scratch": True,
                    }
                    functional, fproblems = _check_hscolour(
                        out_bin, work / "functional", path)
                    problems.extend(
                        f"{tname}/{variant}: {p}" for p in fproblems)
                    record["functional"] = functional
                    record["status"] = ("BUILT" if not fproblems
                                        else "BUILD_FAILED")
                    record["note"] = (
                        f"Real upstream {tname} built from sdist with "
                        f"{variant} compiler; live functional check "
                        f"(--version + sample render) ran end to end.")
                    if record["status"] == "BUILT" and wave1_e2e:
                        e2e_input, origin = _wave1_e2e_inputs(
                            tname, unpacked[tname], work / "e2e-input")
                        e2e, e2e_problems = _run_wave1_e2e(
                            tool=tname, binary=out_bin,
                            input_file=e2e_input, origin=origin,
                            work=work / "e2e", path=path)
                        if e2e is None:
                            problems.extend(
                                f"{tname}/{variant}: {p}"
                                for p in e2e_problems)
                            record["status"] = "BUILD_FAILED"
                            record["note"] += (
                                " Wave 1 e2e CLI check failed "
                                "(fail closed).")
                        else:
                            record["wave1_e2e"] = e2e
                            record["note"] += (
                                f" Wave 1 e2e: {e2e['input_file']} -> "
                                f"{e2e['output_file']} exit 0.")
                    entry["variants"][variant] = record
                built = [r for v, r in entry["variants"].items()
                         if (v in NATIVE_ROLES or v == "temurin-jar")
                         and isinstance(r, dict)
                         and r.get("status") == "BUILT"
                         and isinstance(r.get("functional"), dict)
                         and r["functional"].get("render_sha256")]
                if len(built) >= 2:
                    renders = {r["functional"]["render_sha256"]
                               for r in built}
                    match = len(renders) == 1
                    if not match:
                        problems.append(
                            f"{tname}: cross-variant render differs")
                    entry["cross_variant_render_match"] = match
                else:
                    entry["cross_variant_render_match"] = False
                _apply_jar_stock_comparison(
                    name=tname, entry=entry, src=unpacked[tname],
                    scratch=scratch, path=path, problems=problems)
            elif exe_hits:
                entry["kind"] = "prebuilt-store-binary"
                entry["source"] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "no hscolour sdist offline; functional "
                              "checks run against a nix-built binary",
                    "tarball_dir_glob": "hscolour-*.tar.gz",
                    "store_exe_hits": exe_hits,
                    "store_lib_hits": lib_hits[:10],
                }
                binary = Path(exe_hits[0])
                functional, fproblems = _check_hscolour(
                    binary, scratch / "work-hscolour", path)
                problems.extend(f"hscolour: {p}" for p in fproblems)
                entry["functional"] = functional
                ok = not fproblems
                if ok and wave1_e2e:
                    e2e_w = scratch / "work-hscolour-e2e"
                    e2e_w.mkdir(parents=True, exist_ok=True)
                    e2e_name, e2e_bytes = _WAVE1_E2E_FALLBACK_HSCOLOUR
                    e2e_input = e2e_w / e2e_name
                    e2e_input.write_bytes(e2e_bytes)
                    e2e, e2e_problems = _run_wave1_e2e(
                        tool="hscolour", binary=binary,
                        input_file=e2e_input,
                        origin="embedded-fallback",
                        work=e2e_w / "out", path=path)
                    if e2e is None:
                        problems.extend(
                            f"hscolour: {p}" for p in e2e_problems)
                        ok = False
                    else:
                        entry["wave1_e2e"] = e2e
                for variant in wanted:
                    if variant == "temurin-jar":
                        if jar_info is None:
                            entry["variants"][variant] = _blocked_jvm(
                                java, java_version, jar_compiler)
                        else:
                            entry["variants"][variant] = {
                                "status": "MISSING_OFFLINE_SOURCE",
                                "reason": "no hscolour sdist offline to "
                                          "compile with the jar compiler; "
                                          "prebuilt binary is native"}
                        continue
                    if variant not in NATIVE_ROLES:
                        entry["variants"][variant] = {
                            "status": "BLOCKED_COMPILER",
                            "reason": f"{variant} not implemented in "
                                      "flagship-tools slice"}
                        problems.append(
                            f"hscolour/{variant}: variant not implemented")
                        continue
                    entry["variants"][variant] = {
                        "status": ("PREBUILT_VERIFIED"
                                   if ok else "PREBUILT_FAILED"),
                        "shared_binary": True,
                        "note": "Same nix-built hscolour binary "
                                "(hash-verified); cannot rebuild per "
                                "variant without offline source. "
                                "Functional checks ran live.",
                        "functional_ref": True,
                    }
                    if wave1_e2e and ok and entry.get("wave1_e2e"):
                        entry["variants"][variant]["wave1_e2e_ref"] = True
                    if not ok:
                        problems.append(
                            f"hscolour/{variant}: functional checks failed")
            else:
                entry["kind"] = "missing-offline-source"
                entry["source"] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "no hscolour sdist in offline tarball dir "
                              "or realized in the Nix store; rebuild from "
                              "source not possible offline",
                    "tarball_dir_glob": "hscolour-*.tar.gz",
                    "store_exe_globs_attempted":
                        [f"{store_root}/*/bin/hscolour"],
                    "store_exe_hits": exe_hits,
                    "store_lib_hits": lib_hits[:10],
                }
                for variant in wanted:
                    if variant == "temurin-jar":
                        if jar_info is None:
                            entry["variants"][variant] = _blocked_jvm(
                                java, java_version, jar_compiler)
                        else:
                            entry["variants"][variant] = {
                                "status": "MISSING_OFFLINE_SOURCE",
                                "reason": "no hscolour sdist offline to "
                                          "compile with the jar compiler"}
                        continue
                    if variant not in NATIVE_ROLES:
                        entry["variants"][variant] = {
                            "status": "BLOCKED_COMPILER",
                            "reason": f"{variant} not implemented in "
                                      "flagship-tools slice"}
                        continue
                    entry["variants"][variant] = {
                        "status": "MISSING_OFFLINE_SOURCE",
                        "reason": "no source offline; no nix-built exe "
                                  f"in {store_root} (library only)"}
        tools[tname] = entry

    oracle_info: dict = {}
    try:
        manifest = json.loads(ORACLE_MANIFEST.read_text(encoding="utf-8"))
        oracle_info = {
            "compiler": manifest.get("binary_path",
                                     manifest.get("nix_output_path")),
            "version": manifest.get("compiler_version"),
            "ghc_rev": manifest.get("ghc_rev"),
        }
    except OSError:
        oracle_info = {"compiler": None, "version": None}

    doc = {
        "schema": SCHEMA, "tool": TOOL, "tool_version": TOOL_VERSION,
        "commit_sha": _git_head_sha(),
        "jar_compiler": ({"path": str(jar_info["path"]),
                          "version": jar_info["version"],
                          "java": jar_info["java"]}
                         if jar_info else None),
        "compat": _compat_profile(),
        "host": {
            "name": host,
            "platform": sys.platform,
            "machine": platform.machine(),
            "store_dir": str(_store_root()),
        },
        "oracle": oracle_info,
        "variants": [
            {"key": key, "label": VARIANT_BY_KEY[key].label,
             "description": VARIANT_BY_KEY[key].description}
            for key in wanted],
        "selected_variants": list(wanted),
        "wave1_variants": list(WAVE1_VARIANTS),
        "wave1_tools": list(WAVE1_TOOLS),
        "wave1_e2e": wave1_e2e,
        "shellcheck_required": _shellcheck_required(
            selected, wave1_e2e=wave1_e2e,
            require_shellcheck=require_shellcheck),
        "pins_file": str(PINS_FILE),
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
        "tools": tools,
        "timing_note": "wall_seconds are measured live, not byte-stable; "
                       "every other field is deterministic across reruns.",
        "overall": "pass" if not problems else "fail",
        "problems": sorted(set(problems)),
    }
    return doc, sorted(set(problems))


def validate_receipt(doc: dict) -> list[str]:
    """Fail-closed schema/contract checks over the assembled receipt."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["receipt is not an object"]
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema drift: {doc.get('schema')!r}")
    if doc.get("tool") != TOOL:
        problems.append(f"tool drift: {doc.get('tool')!r}")
    sha = doc.get("commit_sha")
    if sha is not None and not re.fullmatch(r"[0-9a-f]{40,64}", str(sha)):
        problems.append(f"commit_sha malformed: {sha!r}")
    host = doc.get("host")
    if host is not None:
        if not isinstance(host, dict):
            problems.append("host is not an object")
        else:
            name = _normalize_host(str(host.get("name", "")))
            if name not in KNOWN_HOSTS:
                problems.append(f"host drift: {host.get('name')!r}")
            for key in ("platform", "machine", "store_dir"):
                if not host.get(key):
                    problems.append(f"host {key} missing")
    try:
        pins = _parse_pins(PINS_FILE)
    except (OSError, ValueError):
        pins = {}
    tools = doc.get("tools")
    if not isinstance(tools, dict):
        return problems + ["tools is not an object"]
    for spec in TOOLS:
        tname = spec["name"]
        entry = tools.get(tname)
        if not isinstance(entry, dict):
            problems.append(f"{tname}: entry missing")
            continue
        if entry.get("version") != spec["version"]:
            problems.append(f"{tname}: version drift: "
                            f"{entry.get('version')!r}")
        if "probe" in json.dumps(entry).lower():
            problems.append(f"{tname}: probe-kernel record forbidden")
        variants = entry.get("variants", {})
        declared = [v.get("key") for v in doc.get("variants", [])
                    if isinstance(v, dict) and v.get("key")]
        declared = declared or list(VARIANTS)
        for unknown in declared:
            if unknown not in VARIANT_BY_KEY:
                problems.append(f"{tname}: unknown variant key {unknown!r}")
        for variant in declared:
            rec = variants.get(variant)
            if not isinstance(rec, dict):
                problems.append(f"{tname}/{variant}: record missing")
                continue
            status = rec.get("status")
            if status in ("BUILT", "PREBUILT_VERIFIED"):
                pass
            elif status in ("BUILD_FAILED", "PREBUILT_FAILED",
                            "BLOCKED_COMPILER"):
                problems.append(f"{tname}/{variant}: {status}: "
                                f"{rec.get('reason', rec.get('note', ''))}")
            elif status in ("MISSING_OFFLINE_SOURCE", "BLOCKED_JVM_COMPILER"):
                if not rec.get("reason"):
                    problems.append(f"{tname}/{variant}: {status} "
                                    f"without reason")
            else:
                problems.append(f"{tname}/{variant}: bad status {status!r}")
            comp = rec.get("compiler")
            if isinstance(comp, dict) and comp.get("path"):
                prefix = str(_store_root()).rstrip("/") + "/"
                if (not str(comp["path"]).startswith(prefix)
                        and not _is_jar_compiler_record(variant, comp)):
                    problems.append(
                        f"{tname}/{variant}: non-store compiler refused "
                        f"(INV-FFI-004): {comp['path']}")
            functional = rec.get("functional")
            if isinstance(functional, dict):
                for key in ("binary_sha256", "render_sha256"):
                    val = functional.get(key)
                    if val is not None and not re.fullmatch(
                            r"[0-9a-f]{64}", val):
                        problems.append(
                            f"{tname}/{variant}: malformed {key}")
            for e2e_problem in _validate_wave1_e2e(rec):
                problems.append(f"{tname}/{variant}: {e2e_problem}")
        entry_e2e = entry.get("wave1_e2e")
        if entry_e2e is not None:
            for e2e_problem in _validate_wave1_e2e(
                    {"wave1_e2e": entry_e2e}):
                problems.append(f"{tname}: entry {e2e_problem}")
        if entry.get("suite") is not None:
            suite = entry["suite"]
            if not isinstance(suite, dict):
                problems.append(f"{tname}: suite is not an object")
            elif suite.get("runner") not in KNOWN_SUITE_RUNNERS:
                problems.append(
                    f"{tname}: unknown suite runner "
                    f"{suite.get('runner')!r}")
            tests = rec.get("tests")
            if isinstance(tests, dict):
                total = tests.get("total", -1)
                if (tests.get("passed", -1) + tests.get("failed", -1)
                        != total or total <= 0):
                    problems.append(
                        f"{tname}/{variant}: inconsistent test counts")
                for case in tests.get("cases", []):
                    if case.get("exit_code") != 0 or case.get("timed_out"):
                        problems.append(
                            f"{tname}/{variant}/{case.get('name')}: "
                            f"test program failed")
        if entry.get("kind") == "real-upstream-build":
            src = entry.get("source", {})
            if src.get("status") != "VERIFIED":
                problems.append(f"{tname}: source not verified")
            elif not re.fullmatch(r"[0-9a-f]{64}",
                                   src.get("sha256", "")):
                problems.append(f"{tname}: source SHA-256 malformed")
            else:
                # Note [receipt pin re-verification]: a well-formed but
                # wrong digest (swapped receipt bytes, bit-rot) must fail
                # closed here, not just where the tarball is unpacked, so
                # the stored receipt is re-checked against the pinned
                # ``nix/hackage-tarballs.nix`` hashes on every validation.
                stem = (spec.get("tarball") or "")[: -len(".tar.gz")]
                pin = pins.get(stem)
                if pin is None:
                    problems.append(f"{tname}: no pin for {stem}")
                elif src.get("sha256") != pin["sha256"]:
                    problems.append(
                        f"{tname}: source SHA-256 mismatch with pin "
                        f"for {stem}")
    return problems


def _refuse_synthetic_candidate(tname: str, variant: str,
                                payload: dict) -> str | None:
    """Refuse a synthetic/mock ingest candidate (fail closed).

    Returns a refusal reason when the candidate's JSON carries a
    synthetic marker (``mock``/``synthetic``/``fake``/``stub``/...) or
    when its binary identity is not an exact 64-hex SHA-256; ``None``
    means the candidate passes this gate (deeper provenance checks
    still apply in ``build_ingest_entries``).
    """
    try:
        blob = json.dumps(payload, sort_keys=True)
    except (TypeError, ValueError):
        return "candidate not JSON-serializable; refused"
    hit = _SYNTHETIC_RE.search(blob)
    if hit:
        return (f"synthetic marker {hit.group(0)!r} in candidate; "
                "mock/synthetic passes are never ingested")
    return None


def _cli_probe_evidence(tname: str, rec: dict,
                        entry_functional: dict | None = None,
                        entry_e2e: dict | None = None
                        ) -> tuple[str | None, str]:
    """Extract executed-CLI probe evidence from a tool variant record.

    Returns ``(binary_sha256, probe_summary)``; ``binary_sha256`` is
    ``None`` when the record names no real executed binary. A Wave 1
    e2e probe (``wave1_e2e``: real tool binary generating ``.hs`` /
    ``.html`` from a real input, exit 0, exact input/output/stdout
    SHA-256) is the strongest evidence and wins when clean. Otherwise a
    record counts as CLI-probed only when a real binary ran end to end:
    for ``alex``/``happy`` that is ``tests.total > 0`` with every
    produced ``*.bin`` program exiting 0 (``cases`` carry per-program
    ``stdout_sha256``); for ``hscolour``/``ShellCheck`` it is a live
    ``functional`` check (``--version`` plus a rendered/corpus run).
    Shared-binary records (``PREBUILT_VERIFIED`` with
    ``functional_ref``/``wave1_e2e_ref``) carry no per-variant
    evidence, so the entry-level ``functional``/``wave1_e2e`` checks
    (``entry_functional``/``entry_e2e``) are accepted as fallback.
    """
    binary_sha: str | None = None
    binary = rec.get("binary") if isinstance(rec, dict) else None
    if isinstance(binary, dict) and isinstance(
            binary.get("sha256"), str):
        binary_sha = binary["sha256"]
    e2e = rec.get("wave1_e2e") if isinstance(rec, dict) else None
    if not isinstance(e2e, dict):
        e2e = entry_e2e
    if isinstance(e2e, dict):
        e2e_clean = (
            e2e.get("exit_code") == 0 and not e2e.get("timed_out")
            and all(re.fullmatch(r"[0-9a-f]{64}", str(e2e.get(k, "")))
                    for k in ("input_sha256", "output_sha256",
                              "stdout_sha256", "binary_sha256"))
            and int(e2e.get("output_bytes") or 0) > 0
            and int(e2e.get("input_bytes") or 0) > 0)
        if e2e_clean:
            val = e2e.get("binary_sha256")
            if isinstance(val, str) and re.fullmatch(
                    r"[0-9a-f]{64}", val):
                binary_sha = val
            return (binary_sha,
                    f"wave1-e2e {tname} {e2e.get('input_file')}->"
                    f"{e2e.get('output_file')} exit 0")
    functional = rec.get("functional") if isinstance(rec, dict) else None
    if not isinstance(functional, dict):
        functional = entry_functional
    if isinstance(functional, dict):
        for key in ("binary_sha256",):
            val = functional.get(key)
            if isinstance(val, str) and re.fullmatch(r"[0-9a-f]{64}", val):
                binary_sha = val
        version = str(functional.get("version", ""))
        if tname == "hscolour":
            render = str(functional.get("render_sha256", ""))
            if (version and "hscolour" in version.lower()
                    and re.fullmatch(r"[0-9a-f]{64}", render)
                    and int(functional.get("render_bytes") or 0) > 0):
                return binary_sha, f"hscolour {version.splitlines()[0][:80]}"
        elif tname == "ShellCheck":
            total = int(functional.get("total") or 0)
            failed = int(functional.get("failed") or 0)
            if (version and "0.11.0" in version and total > 0
                    and failed == 0):
                return (binary_sha,
                        f"shellcheck {version.splitlines()[0][:80]} "
                        f"corpus={total}")
        else:
            if version:
                return binary_sha, version.splitlines()[0][:80]
    tests = rec.get("tests") if isinstance(rec, dict) else None
    if isinstance(tests, dict):
        total = int(tests.get("total") or 0)
        failed = int(tests.get("failed") or 0)
        passed = int(tests.get("passed") or 0)
        cases = tests.get("cases") if isinstance(
            tests.get("cases"), list) else []
        if (total > 0 and failed == 0 and passed == total and cases
                and all(isinstance(c, dict)
                        and c.get("exit_code") == 0
                        and not c.get("timed_out")
                        and re.fullmatch(r"[0-9a-f]{64}",
                                         str(c.get("stdout_sha256", "")))
                        for c in cases)):
            return binary_sha, f"upstream-suite {passed}/{total} exit 0"
    return None, ""


def build_ingest_entries(doc: dict) -> tuple[dict, list[str]]:
    """Provenance-checked ingest candidates from a tools receipt.

    Only ``BUILT``/``PREBUILT_VERIFIED`` records become candidates, and
    only when they name (1) an exact real binary SHA-256, (2) executed
    CLI probe output (upstream suite exit 0 or live ``--version`` +
    functional check), and (3) a canonical ``compiler_variants.py``
    variant key. Anything synthetic, unprobed, hash-malformed, or
    off-key is refused fail-closed. Returns ``({app: {variant:
    entry}}``, ``problems``); an empty map with problems means nothing
    is ingestible.
    """
    problems: list[str] = []
    if not isinstance(doc, dict):
        return {}, ["receipt is not an object"]
    if doc.get("tool") != TOOL:
        return {}, [f"ingest refused: tool drift: {doc.get('tool')!r}"]
    if doc.get("schema") != SCHEMA:
        return {}, [f"ingest refused: schema drift: {doc.get('schema')!r}"]
    # Note [legacy host-absent receipts]: receipts written before the
    # ``--host`` schema addition carry no host identity. They are
    # ingestible only when ``overall == "pass"`` (i.e. ``validate_receipt``
    # passed at write time) and their entries record ``host: None``
    # with a ``legacy-no-host`` marker — a host is never invented, so a
    # Linux-9 run can never be mislabeled ``local`` or vice versa. Any
    # *present but unknown* host is still refused fail-closed.
    host = doc.get("host") if isinstance(doc.get("host"), dict) else {}
    host_name: str | None = _normalize_host(str(host.get("name", "")))
    legacy_no_host = False
    if host.get("name") is None:
        if doc.get("overall") != "pass":
            return {}, ["ingest refused: host-absent receipt without "
                        "overall pass"]
        host_name = None
        legacy_no_host = True
    elif host_name not in KNOWN_HOSTS:
        return {}, [f"ingest refused: unknown host "
                    f"{host.get('name')!r}"]
    entries: dict[str, dict[str, dict]] = {}
    tools = doc.get("tools")
    if not isinstance(tools, dict):
        return {}, ["ingest refused: tools is not an object"]
    for spec in TOOLS:
        tname = spec["name"]
        entry = tools.get(tname)
        if not isinstance(entry, dict):
            continue
        variants = entry.get("variants")
        if not isinstance(variants, dict):
            continue
        for variant, rec in variants.items():
            if variant not in VARIANT_BY_KEY:
                problems.append(f"{tname}/{variant}: ingest refused: "
                                "unknown variant key")
                continue
            if not isinstance(rec, dict) or rec.get("status") not in (
                    "BUILT", "PREBUILT_VERIFIED"):
                continue
            refusal = _refuse_synthetic_candidate(tname, variant, rec)
            if refusal is not None:
                problems.append(f"{tname}/{variant}: ingest refused: "
                                f"{refusal}")
                continue
            entry_functional = entry.get("functional")
            if not isinstance(entry_functional, dict):
                entry_functional = None
            entry_e2e = entry.get("wave1_e2e")
            if not isinstance(entry_e2e, dict):
                entry_e2e = None
            binary_sha, probe = _cli_probe_evidence(
                tname, rec, entry_functional, entry_e2e)
            if binary_sha is None or not probe:
                problems.append(
                    f"{tname}/{variant}: ingest refused: no executed "
                    "CLI probe evidence (suite exit 0 or live "
                    "functional check required)")
                continue
            if not re.fullmatch(r"[0-9a-f]{64}", binary_sha):
                problems.append(
                    f"{tname}/{variant}: ingest refused: malformed "
                    "binary SHA-256")
                continue
            comp = rec.get("compiler") if isinstance(
                rec.get("compiler"), dict) else {}
            comp_path = str(comp.get("path", "")) if comp else ""
            if comp and not comp_path.startswith(
                    str(_store_root()).rstrip("/") + "/") \
                    and not _is_jar_compiler_record(variant, comp):
                problems.append(
                    f"{tname}/{variant}: ingest refused: non-store "
                    f"compiler (INV-FFI-004): {comp_path}")
                continue
            src = entry.get("source") if isinstance(
                entry.get("source"), dict) else {}
            build = rec.get("build") if isinstance(
                rec.get("build"), dict) else {}
            tests = rec.get("tests") if isinstance(
                rec.get("tests"), dict) else {}
            e2e = rec.get("wave1_e2e") if isinstance(
                rec.get("wave1_e2e"), dict) else entry_e2e
            if "wave1_e2e" in rec and not isinstance(
                    rec.get("wave1_e2e"), dict):
                problems.append(
                    f"{tname}/{variant}: ingest refused: malformed "
                    "wave1_e2e probe (not an object)")
                continue
            if isinstance(e2e, dict):
                e2e_ok = (
                    e2e.get("exit_code") == 0
                    and not e2e.get("timed_out")
                    and all(re.fullmatch(r"[0-9a-f]{64}",
                                         str(e2e.get(k, "")))
                            for k in ("input_sha256", "output_sha256",
                                      "stdout_sha256", "binary_sha256"))
                    and int(e2e.get("output_bytes") or 0) > 0
                    and int(e2e.get("input_bytes") or 0) > 0)
                if not e2e_ok:
                    problems.append(
                        f"{tname}/{variant}: ingest refused: malformed "
                        "or failed wave1_e2e probe")
                    continue
            candidate: dict = {
                "app": tname,
                "variant": variant,
                "status": ("BUILT+TESTED" if rec.get("status") == "BUILT"
                           else "PREBUILT_VERIFIED"),
                "phase": "full-upstream-build",
                "tool": TOOL,
                "tool_version": TOOL_VERSION,
                "host": host_name,
                "compiler": comp_path or None,
                "compiler_version": (comp.get("version") if comp
                                     else None),
                "output_sha256": binary_sha,
                "tarball": spec.get("tarball"),
                "tarball_sha256": (src.get("sha256") if isinstance(
                    src.get("sha256"), str) else None),
                "source_provenance": src.get("provenance"),
                "build_command": list(build.get("command", [])),
                "build_exit": build.get("exit_code"),
                "test_command": list(tests.get("command", [])) or None,
                "test_exit": tests.get("exit_code"),
                "test_passed": tests.get("passed"),
                "test_failed": tests.get("failed"),
                "cli_probe": probe,
            }
            if isinstance(e2e, dict):
                candidate["wave1_e2e_input"] = e2e.get("input_file")
                candidate["wave1_e2e_input_sha256"] = e2e.get(
                    "input_sha256")
                candidate["wave1_e2e_output"] = e2e.get("output_file")
                candidate["wave1_e2e_output_sha256"] = e2e.get(
                    "output_sha256")
                candidate["wave1_e2e_stdout_sha256"] = e2e.get(
                    "stdout_sha256")
                candidate["wave1_e2e_command"] = list(
                    e2e.get("command", []))
            entries.setdefault(tname, {})[variant] = candidate
    return entries, problems


def merge_tools_receipt_into_status(
        doc: dict, status_path: Path = DEFAULT_STATUS) -> list[str]:
    """Merge provenance-checked tool builds into ``flagship-apps-status.json``.

    Only entries that pass ``build_ingest_entries`` (exact binary
    SHA-256, executed CLI probe, canonical variant key, no synthetic
    markers) reach ``full_builds[app][variant]``. Sibling variants and
    apps outside this receipt are preserved verbatim; existing probe /
    ``apps`` / ``ffm_boundary`` content is never rewritten. A
    ``tools_real_ingest`` provenance record names the ingesting tool,
    host, and overall verdict. Refusals fail closed (non-empty return)
    and write nothing.
    """
    entries, problems = build_ingest_entries(doc)
    if problems:
        return problems
    if not entries:
        return ["ingest refused: receipt holds no BUILT/"
                "PREBUILT_VERIFIED tool records"]
    try:
        status_doc = json.loads(status_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        return [f"ingest refused: status document unreadable: {exc}"]
    if not isinstance(status_doc, dict):
        return ["ingest refused: status document is not an object"]
    full = status_doc.get("full_builds")
    if not isinstance(full, dict):
        return ["ingest refused: status full_builds is not an object"]
    for app, per in entries.items():
        merged = dict(full.get(app, {}) or {})
        merged.update(per)
        full[app] = merged
    status_doc["full_builds"] = full
    host = doc.get("host") if isinstance(doc.get("host"), dict) else {}
    legacy = host.get("name") is None
    status_doc["tools_real_ingest"] = {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "host": host.get("name"),
        "legacy_no_host": legacy,
        "overall": doc.get("overall"),
        "apps": sorted(entries),
    }
    status_path.write_text(
        json.dumps(status_doc, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")
    return []


def render_dashboard() -> dict:
    """Re-render FLAGSHIP-DASHBOARD artifacts after a successful ingest.

    Runs ``scripts/render_flagship_dashboard.py --check`` argv-style in
    its own process session with a bounded timeout; the dashboard
    script reads ``flagship-apps-status.json`` itself, so no record
    crosses the boundary except the exit code and tail output.
    """
    return _run_child([sys.executable, str(DASHBOARD_SCRIPT), "--check"],
                      cwd=ROOT, timeout=SHORT_TIMEOUT)


def dispatch_linux9(*, variant: str | None = None,
                    timeout: float = 600.0,
                    stage_dir: str | None = None,
                    wave1_e2e: bool = False,
                    require_shellcheck: bool = False,
                    jar_compiler: str | None = None) -> dict:
    """Run the Wave 1 probe on ``x86_64-linux-9`` and fetch its receipt.

    Stages the two driver scripts plus the tarball pins into
    ``stage_dir`` (default ``WAVE1_REMOTE_WORKDIR``) on the builder via
    ``scripts/remote_ssh.sh --rsync`` (incremental, never a full
    tarball), runs ``--check --host x86_64-linux-9`` there under a
    bounded timeout, and fetches the remote receipt back. Returns a
    record with the staged paths, the remote command, and the local
    path of the fetched receipt (``None`` when the leg failed). All
    failures are fail-closed records, never silent skips. The remote
    leg runs only the staged driver (never ``muse``): a remote command
    naming ``muse`` is refused fail-closed.
    """
    record: dict = {"host": HOST_LINUX_9, "staged": [],
                    "remote_command": [], "fetched_receipt": None,
                    "problems": [], "commit_sha": _git_head_sha(),
                    "jar_compiler": jar_compiler,
                    "stage_dir": stage_dir or WAVE1_REMOTE_WORKDIR,
                    "remote_runs_muse": False}
    stage = stage_dir or WAVE1_REMOTE_WORKDIR
    local_files = [
        (ROOT / "scripts" / "run_flagship_tools_real.py",
         f"{stage}/scripts/run_flagship_tools_real.py"),
        (ROOT / "scripts" / "compiler_variants.py",
         f"{stage}/scripts/compiler_variants.py"),
        (PINS_FILE, f"{stage}/nix/hackage-tarballs.nix"),
    ]
    for local, _remote in local_files:
        if not local.is_file():
            record["problems"].append(f"stage source missing: {local}")
            return record
    # Note [one rsync per file]: rsync refuses a source list mixing
    # local paths and ``host:path`` remotes (``remote file in list of
    # local sources``), so each staged file gets its own bounded
    # ``--rsync`` call instead of one combined argv.
    mkdir_rec = _run_child(
        [str(REMOTE_SSH), "--timeout", str(int(timeout)), HOST_LINUX_9,
         "mkdir", "-p", f"{stage}/scripts", f"{stage}/nix"],
        cwd=ROOT, timeout=timeout)
    if mkdir_rec["exit_code"] != 0 or mkdir_rec["timed_out"]:
        record["problems"].append("remote stage mkdir failed")
        record["rsync_stderr_tail"] = mkdir_rec["stderr"][-500:]
        return record
    staged: list[str] = []
    for local, remote in local_files:
        rsync_rec = _run_child(
            [str(REMOTE_SSH), "--rsync", "-az", str(local),
             f"{HOST_LINUX_9}:{remote}"], cwd=ROOT, timeout=timeout)
        if rsync_rec["exit_code"] != 0 or rsync_rec["timed_out"]:
            record["rsync_failed_file"] = remote
            record["rsync_stderr_tail"] = rsync_rec["stderr"][-500:]
            record["problems"].append(
                f"remote stage rsync failed for {remote}")
            return record
        staged.append(remote)
    record["staged"] = staged
    # Note [remote interpreter discovery]: the builder's non-interactive
    # PATH has no ``python3`` (NixOS); resolve a store interpreter
    # dynamically instead of hardcoding a store hash (INV-FFI-004).
    py_rec = _run_child(
        [str(REMOTE_SSH), "--timeout", str(int(timeout)), HOST_LINUX_9,
         "ls -d /nix/store/*python3-*/bin/python3"],
        cwd=ROOT, timeout=timeout)
    py_cands = sorted(
        line.strip() for line in py_rec["stdout"].splitlines()
        if line.strip().endswith("/bin/python3"))
    if py_rec["exit_code"] != 0 or not py_cands:
        record["problems"].append("remote python3 discovery failed")
        record["remote_stderr_tail"] = py_rec["stderr"][-500:]
        return record
    record["remote_python"] = py_cands[0]
    remote_cmd = [str(REMOTE_SSH), "--timeout", str(int(timeout)),
                  HOST_LINUX_9, py_cands[0],
                  f"{stage}/scripts/run_flagship_tools_real.py",
                  "--check", "--host", HOST_LINUX_9,
                  "--receipt", f"{stage}/flagship-tools-real-receipt.json"]
    if variant:
        remote_cmd += ["--variant", variant]
    if wave1_e2e:
        remote_cmd += ["--wave1-e2e"]
    if require_shellcheck:
        remote_cmd += ["--require-shellcheck"]
    if jar_compiler:
        remote_cmd += ["--jar-compiler", jar_compiler]
    if any("muse" in str(a) for a in remote_cmd):
        record["remote_command"] = remote_cmd
        record["remote_runs_muse"] = True
        record["problems"].append(
            "remote leg must never run muse; refused")
        return record
    record["remote_command"] = remote_cmd
    run_rec = _run_child(remote_cmd, cwd=ROOT, timeout=timeout + 60.0)
    record["remote"] = {k: run_rec[k] for k in
                        ("command", "exit_code", "wall_seconds",
                         "timed_out")}
    record["remote_stdout_tail"] = run_rec["stdout"][-1000:]
    record["remote_stderr_tail"] = run_rec["stderr"][-500:]
    if run_rec["exit_code"] != 0 or run_rec["timed_out"]:
        record["problems"].append("remote --check failed")
        return record
    fetched = Path(tempfile.gettempdir()) / (
        "flagship-tools-real-receipt-linux-9.json")
    fetch_rec = _run_child(
        [str(REMOTE_SSH), "--rsync", "-az",
         f"{HOST_LINUX_9}:{stage}/flagship-tools-real-receipt.json",
         str(fetched)], cwd=ROOT, timeout=timeout)
    record["fetch"] = {k: fetch_rec[k] for k in
                       ("command", "exit_code", "wall_seconds",
                        "timed_out")}
    if fetch_rec["exit_code"] != 0 or fetch_rec["timed_out"]:
        record["problems"].append("remote receipt fetch failed")
        return record
    record["fetched_receipt"] = str(fetched)
    return record


def dry_run_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   host: str,
                   selected: tuple[str, ...] | None = None,
                   wave1_e2e: bool = False,
                   require_shellcheck: bool = False,
                   jar_compiler: str | None = None
                   ) -> tuple[dict, list[str]]:
    """Resolve toolchains/tarballs/pins; print the plan without building.

    No compiler is invoked beyond ``--version``, no tarball is
    unpacked for building, and nothing is written: the returned plan
    records per-tool source status (hash-verified, fallback, or
    honestly missing), the upstream suite runner each verified source
    would execute, and whether the plan could execute on this machine
    (``can_execute_here`` with a remote command when it cannot).
    ``selected`` restricts the planned variants (default: all). With
    ``wave1_e2e`` the plan additionally names the e2e input each
    verified tool would generate from (sdist grammar/source, or
    ``embedded-fallback``), still without building.
    """
    host = _normalize_host(host)
    wanted = tuple(selected) if selected else VARIANTS
    problems: list[str] = []
    try:
        pins = _parse_pins(PINS_FILE)
    except (OSError, ValueError) as exc:
        return {}, [f"pin parse failed: {exc}"]
    if tarball_dir is None or not tarball_dir.is_dir():
        problems.append("offline tarball dir missing: "
                        "ghc-hackage-offline-tarballs not realized")
    tool_bins: dict[str, dict] = {}
    for key, pattern, exe in (
            ("make", "/nix/store/*-gnumake-*/bin", "make"),
            ("diff", "/nix/store/*-diffutils-*/bin", "diff"),
            ("sed", "/nix/store/*-gnused-*/bin", "sed"),
            ("coreutils", "/nix/store/*-coreutils-*/bin", "rm")):
        found = _resolve_store_bin(pattern, exe)
        tool_bins[key] = {"path": str(found) if found else None}
    cc = _resolve_store_cc()
    tool_bins["cc"] = {"path": str(cc) if cc else None}
    compilers: dict[str, dict] = {}
    for role in wanted:
        if role not in NATIVE_ROLES:
            continue
        try:
            override = (stock_ghc if role == "stock"
                        else oracle_ghc if role == "stock-stable-ghc"
                        else None)
            ghc, version = _resolve_compiler(role, override)
            compilers[role] = {"path": str(ghc), "version": version,
                               "status": "RESOLVED"}
        except (SystemExit, OSError) as exc:
            compilers[role] = {"path": None, "version": None,
                               "status": "BLOCKED", "reason": str(exc)}
            problems.append(f"{role}: {exc}")
    if "temurin-jar" in wanted:
        try:
            resolved_jar = _resolve_jar_compiler(jar_compiler)
            if resolved_jar is None:
                compilers["temurin-jar"] = {
                    "path": None, "version": None,
                    "status": "BLOCKED_JVM_COMPILER",
                    "reason": "no live JVM compiler resolves via "
                    "--jar-compiler / env / in-tree / PATH"}
            else:
                compilers["temurin-jar"] = {
                    "path": str(resolved_jar),
                    "version": _jar_compiler_version(resolved_jar),
                    "status": "RESOLVED", "jar_compiler": True}
        except (SystemExit, OSError) as exc:
            compilers["temurin-jar"] = {
                "path": None, "version": None, "status": "BLOCKED",
                "reason": str(exc)}
            problems.append(f"temurin-jar: {exc}")
    sources: dict[str, dict] = {}
    if tarball_dir is not None and tarball_dir.is_dir():
        for spec in TOOLS:
            name = spec["tarball"]
            if name is None:
                continue
            tb = tarball_dir / name
            origin = "tarball-dir"
            if not tb.is_file():
                fallback = _store_tarball_fallback(name)
                if fallback is not None:
                    tb = fallback
                    origin = "nix-store-fallback"
            stem = name[: -len(".tar.gz")]
            pin = pins.get(stem)
            if pin is None:
                sources[spec["name"]] = {
                    "status": "CORRUPT", "reason": f"no pin for {stem}"}
                problems.append(f"{spec['name']}: no pin for {stem}")
                continue
            if not tb.is_file():
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "absent offline",
                    "tarball_dir_glob": f"{stem}.tar.gz"}
                continue
            digest = _sha256_file(tb)
            if digest != pin["sha256"]:
                sources[spec["name"]] = {
                    "status": "CORRUPT",
                    "reason": "digest mismatch; refused (fail closed)"}
                problems.append(
                    f"{spec['name']}: SHA-256 mismatch for {name}")
                continue
            sources[spec["name"]] = {
                "status": "VERIFIED", "sha256": digest,
                "origin": origin, "store_tarball": str(tb)}
    with tempfile.TemporaryDirectory(
            prefix="flagship-tools-dry-run-") as tmp:
        suites: dict[str, dict] = {}
        e2e_inputs: dict[str, dict] = {}
        for spec in TOOLS:
            rec = sources.get(spec["name"], {})
            if rec.get("status") != "VERIFIED":
                continue
            name = spec["tarball"]
            assert name is not None
            tb = Path(rec["store_tarball"])
            dest = Path(tmp) / f"src-{spec['name']}"
            dest.mkdir(parents=True, exist_ok=True)
            try:
                top = _safe_unpack(tb, dest)
            except (ValueError, tarfile.TarError, OSError) as exc:
                problems.append(f"{spec['name']}: unpack refused: {exc}")
                sources[spec["name"]] = {
                    "status": "CORRUPT",
                    "reason": f"unpack refused (fail closed): {exc}"}
                continue
            suites[spec["name"]] = _describe_suite(top, spec["name"])
            if wave1_e2e and spec["name"] in WAVE1_TOOLS:
                input_name = _wave1_e2e_input_name(spec["name"], top)
                e2e_inputs[spec["name"]] = {
                    "input": input_name or "embedded-fallback",
                    "origin": ("sdist-tests" if input_name is not None
                               else "embedded-fallback"),
                }
    can_execute = (host == HOST_LOCAL or
                   (sys.platform.startswith("linux")
                    and platform.machine() == "x86_64"
                    and host == HOST_LINUX_9))
    plan = {
        "tool": TOOL,
        "mode": "dry-run",
        "commit_sha": _git_head_sha(),
        "compat": _compat_profile(),
        "host": {
            "name": host,
            "platform": sys.platform,
            "machine": platform.machine(),
            "store_dir": str(_store_root()),
            "can_execute_here": can_execute,
            "remote_command": (
                None if can_execute else
                "scripts/remote_ssh.sh x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_tools_real.py --check "
                "--host x86_64-linux-9"),
        },
        "compilers": compilers,
        "tool_bins": tool_bins,
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
        "selected_variants": list(wanted),
        "wave1_variants": list(WAVE1_VARIANTS),
        "wave1_tools": list(WAVE1_TOOLS),
        "wave1_e2e": wave1_e2e,
        "shellcheck_required": _shellcheck_required(
            selected, wave1_e2e=wave1_e2e,
            require_shellcheck=require_shellcheck),
        "e2e_inputs": e2e_inputs,
        "sources": sources,
        "suites": suites,
        "notes": ("no builds ran; sources hash-verified only; "
                  "nothing written"),
    }
    return plan, sorted(set(problems))


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs live and writes the receipt (default path)."""
    ap = argparse.ArgumentParser(
        description="Real full-upstream flagship tool builds.")
    ap.add_argument("--check", action="store_true",
                    help="run live builds/tests and write the receipt")
    ap.add_argument("--dry-run", action="store_true",
                    help="resolve toolchains/tarballs/pins and print "
                         "the execution plan as JSON without building")
    ap.add_argument("--host", default=HOST_LOCAL,
                    help="machine the run describes: local (default) or "
                         "x86_64-linux-9 (alias linux-9)")
    ap.add_argument("--receipt", default=str(DEFAULT_RECEIPT),
                    help="receipt output path")
    ap.add_argument("--tarball-dir", default=None,
                    help="override offline tarball dir (tests only)")
    ap.add_argument("--stock-ghc", default=None,
                    help="override stock compiler (refusal tests only)")
    ap.add_argument("--oracle-ghc", default=None,
                    help="override oracle compiler (refusal tests only)")
    ap.add_argument("--variant", action="append", default=None,
                    help="restrict to canonical variant key(s); repeatable "
                         "and comma-separated (e.g. --variant wave1 or "
                         "--variant stock,ghc-ng-ncg,ghc-ng-llvm,"
                         "temurin-jar). Default: all variants.")
    ap.add_argument("--ingest-into", default=None,
                    help="ingest the receipt into a flagship-apps-status.json "
                         "document with provenance checks (exact binary "
                         "SHA-256, executed CLI probe, canonical variant "
                         "key; synthetic/mock passes refused). With --check, "
                         "ingests the just-written receipt; without --check, "
                         "ingests the existing file at --receipt.")
    ap.add_argument("--render-dashboard", action="store_true",
                    help="re-render FLAGSHIP-DASHBOARD artifacts "
                         "(render_flagship_dashboard.py --check) after a "
                         "successful ingest")
    ap.add_argument("--dispatch-linux-9", action="store_true",
                    help="run the Wave 1 probe on x86_64-linux-9 via "
                         "scripts/remote_ssh.sh (stage, remote --check "
                         "--host x86_64-linux-9, fetch receipt) and ingest "
                         "the fetched receipt when --ingest-into is given")
    ap.add_argument("--wave1-e2e", action="store_true",
                    help="arm the Wave 1 end-to-end CLI probe stage "
                         "(real tool binary generates .hs/.html from a "
                         "real input; SHA-256 recorded per variant)")
    ap.add_argument("--require-shellcheck", action="store_true",
                    help="fail the run when no real ShellCheck 0.11.0 "
                         "binary is discoverable in the Nix store; "
                         "without it, a --variant wave1 / --wave1-e2e "
                         "run records honest MISSING_OFFLINE_SOURCE "
                         "for ShellCheck instead of failing the Wave 1 "
                         "gate (real checks still run whenever a "
                         "0.11.0 binary is present)")
    ap.add_argument("--linux9", action="store_true",
                    help="shorthand for --host x86_64-linux-9")
    ap.add_argument("--target-variant", action="append", default=None,
                    help="same as --variant (repeatable, comma-separated; "
                         "the union of --variant and --target-variant "
                         "is built)")
    ap.add_argument("--ghc", default=None,
                    help="pinned compiler override for the single "
                         "selected native variant (store-enforced, "
                         "INV-FFI-004)")
    ap.add_argument("--jar-compiler", default=None,
                    help="live ghc-style JVM jar compiler for "
                         "temurin-jar (wins over LINUX9_JAR_COMPILER "
                         "env, .build/install/bin/"
                         "jvm-unknown-java25-ghc, native-cli, PATH; "
                         "set-but-unresolvable fails closed)")
    ap.add_argument("--remote-workdir", default=WAVE1_REMOTE_WORKDIR,
                    help="remote staging dir on x86_64-linux-9 "
                         f"(default: {WAVE1_REMOTE_WORKDIR})")
    args = ap.parse_args(argv)
    if args.check and args.dry_run:
        print("error: --check and --dry-run are mutually exclusive",
              file=sys.stderr)
        return 2
    if args.dispatch_linux_9 and args.dry_run:
        print("error: --dispatch-linux-9 needs a live remote run, not "
              "--dry-run", file=sys.stderr)
        return 2
    if args.render_dashboard and not args.ingest_into:
        print("error: --render-dashboard requires --ingest-into",
              file=sys.stderr)
        return 2
    if not args.check and not args.dry_run and not args.ingest_into \
            and not args.dispatch_linux_9:
        ap.print_help()
        return 2
    if args.linux9 and args.host != HOST_LOCAL:
        print("error: --linux9 conflicts with an explicit --host "
              f"(got {args.host!r})", file=sys.stderr)
        return 2
    if args.ghc and (args.stock_ghc or args.oracle_ghc):
        print("error: --ghc conflicts with --stock-ghc/--oracle-ghc "
              "(one compiler override per role)", file=sys.stderr)
        return 2
    try:
        host_arg = HOST_LINUX_9 if args.linux9 else args.host
        host = _check_host_gate(
            host_arg) if args.check else _normalize_host(host_arg)
        if host not in KNOWN_HOSTS:
            raise SystemExit(f"error: unknown --host: {host_arg}")
        selected = _parse_variant_selection(
            (args.variant or []) + (args.target_variant or []) or None)
        ghc_overrides = _apply_ghc_override(selected, args.ghc)
        tarball_dir = _resolve_tarball_dir(args.tarball_dir)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    if args.dispatch_linux_9:
        variant_arg = ",".join(selected) if selected else "wave1"
        dispatched = dispatch_linux9(
            variant=variant_arg, stage_dir=args.remote_workdir,
            wave1_e2e=args.wave1_e2e,
            require_shellcheck=args.require_shellcheck,
            jar_compiler=args.jar_compiler)
        print(json.dumps(
            {k: v for k, v in dispatched.items() if k != "problems"},
            indent=2, sort_keys=True, default=str))
        for problem in dispatched.get("problems", []):
            print(f"problem: {problem}", file=sys.stderr)
        if dispatched.get("problems") or not dispatched.get(
                "fetched_receipt"):
            return 1
        if args.ingest_into:
            try:
                fetched_doc = json.loads(
                    Path(dispatched["fetched_receipt"]).read_text(
                        encoding="utf-8"))
            except (OSError, ValueError) as exc:
                print(f"problem: fetched receipt unreadable: {exc}",
                      file=sys.stderr)
                return 1
            ingest_problems = merge_tools_receipt_into_status(
                fetched_doc, Path(args.ingest_into))
            for problem in ingest_problems:
                print(f"problem: {problem}", file=sys.stderr)
            if ingest_problems:
                return 1
            print(f"ingested: {args.ingest_into}")
            if args.render_dashboard:
                dash = render_dashboard()
                print(f"dashboard: exit={dash['exit_code']}")
                if dash["exit_code"] != 0 or dash["timed_out"]:
                    print(f"problem: dashboard render failed: "
                          f"{dash['stderr'][-500:]}", file=sys.stderr)
                    return 1
        return 0
    if args.dry_run:
        plan, problems = dry_run_status(
            tarball_dir=tarball_dir, stock_ghc=args.stock_ghc,
            oracle_ghc=args.oracle_ghc, host=host, selected=selected,
            wave1_e2e=args.wave1_e2e,
            require_shellcheck=args.require_shellcheck,
            jar_compiler=args.jar_compiler)
        print(json.dumps(plan, indent=2, sort_keys=True))
        for problem in problems:
            print(f"problem: {problem}", file=sys.stderr)
        return 0
    if args.ingest_into and not args.check:
        try:
            only_doc = json.loads(
                Path(args.receipt).read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            print(f"error: receipt unreadable: {exc}", file=sys.stderr)
            return 2
        ingest_problems = merge_tools_receipt_into_status(
            only_doc, Path(args.ingest_into))
        for problem in ingest_problems:
            print(f"problem: {problem}", file=sys.stderr)
        if ingest_problems:
            return 1
        print(f"ingested: {args.ingest_into}")
        if args.render_dashboard:
            dash = render_dashboard()
            print(f"dashboard: exit={dash['exit_code']}")
            if dash["exit_code"] != 0 or dash["timed_out"]:
                print(f"problem: dashboard render failed: "
                      f"{dash['stderr'][-500:]}", file=sys.stderr)
                return 1
        return 0
    with tempfile.TemporaryDirectory(
            prefix="flagship-tools-real-") as tmp:
        doc, problems = collect_status(
            tarball_dir=tarball_dir, stock_ghc=args.stock_ghc,
            oracle_ghc=args.oracle_ghc, scratch=Path(tmp), host=host,
            selected=selected, wave1_e2e=args.wave1_e2e,
            ghc_overrides=ghc_overrides,
            require_shellcheck=args.require_shellcheck,
            jar_compiler=args.jar_compiler)
    validation = validate_receipt(doc)
    all_problems = sorted(set(problems) | set(validation))
    doc["overall"] = "pass" if not all_problems else "fail"
    doc["problems"] = all_problems
    receipt = Path(args.receipt)
    receipt.parent.mkdir(parents=True, exist_ok=True)
    receipt.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                       encoding="utf-8")
    for problem in all_problems:
        print(f"problem: {problem}", file=sys.stderr)
    print(f"overall: {doc['overall']} receipt: {receipt}")
    if doc["overall"] != "pass":
        return 1
    if args.ingest_into:
        ingest_problems = merge_tools_receipt_into_status(
            doc, Path(args.ingest_into))
        for problem in ingest_problems:
            print(f"problem: {problem}", file=sys.stderr)
        if ingest_problems:
            return 1
        print(f"ingested: {args.ingest_into}")
        if args.render_dashboard:
            dash = render_dashboard()
            print(f"dashboard: exit={dash['exit_code']}")
            if dash["exit_code"] != 0 or dash["timed_out"]:
                print(f"problem: dashboard render failed: "
                      f"{dash['stderr'][-500:]}", file=sys.stderr)
                return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
