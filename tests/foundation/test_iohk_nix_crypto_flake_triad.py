# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-FFI-004 + INV-TEST-005 static flake/crypto/track triad (<5s, stdlib only).

Audits the Nix-flake crypto overlay contract and the flagship/Stackage
card honesty without running ``nix build`` (or any subprocess): pure
text/JSON/AST checks over ``flake.nix``, ``flake.lock``,
``nix/flagship-native-deps.nix``, ``docs/reports/project-tracks.json``
and the dashboard inputs. The deep Nix-evaluation leg stays owned by
``tests/foundation/test_flagship_native_deps_triad.py`` (``nix eval
--offline``); this file owns the flake/lock wiring, the refusal
surface, and the track/dashboard metadata.

Audit outcome locked in (2026-11-30, offline, CPU-light):
* ``flake.nix`` / ``flake.lock`` do NOT yet pin a live ``iohk-nix``
  input (documented deferral: ``iohkNix = null`` until the network
  allows ``nix flake lock``; live ``nix flake lock`` update is the
  explicit next step, not part of this slice). Zero ad-hoc
  Homebrew/system/mutable provisioning references (PASS).
* ``docs/reports/project-tracks.json`` obeys INV-TEST-005 (PASS):
  ``flagship-probes`` DONE is probe-scoped with live receipts and
  defers full builds to ACTIVE ``flagship-apps`` (9 per-app cards);
  ``stackage-conformance`` / ``release-distribution`` honestly ACTIVE.
* Dashboard gates green: ``render_flagship_dashboard --check`` and
  ``render_stackage_dashboard --check`` OK.

* Regression: flake inputs match lock root inputs; the ``iohk-nix``
  wiring is in exactly one consistent mode (live pin or documented
  absent-offline, never half-wired); cross-file symbol references to
  the real-builds tool resolve (the ``PINNED_VERSIONS`` vs real
  ``PINNED`` docstring drift failed before the fix, passes after).
* Positive (+): lock nodes carry pinned rev+narHash; no ad-hoc native
  provisioning; the cardano triple names ``iohkNix.overlays.crypto``;
  pinned store paths are well formed; pure apps ship no native libs;
  DONE tracks carry live receipts; dashboard app/variant inputs agree.
* Negative (-): ad-hoc prefix provisioning, stock-nixpkgs triple
  repoints, premature DONE tracks, dangling lock inputs, and missing
  files all fail closed (problem lists, never crashes).
"""

from __future__ import annotations

import ast
import importlib.util
import json
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FLAKE_NIX = ROOT / "flake.nix"
FLAKE_LOCK = ROOT / "flake.lock"
NIX_DIR = ROOT / "nix"
CRYPTO_MODULE = NIX_DIR / "flagship-native-deps.nix"
TRACKS_JSON = ROOT / "docs" / "reports" / "project-tracks.json"
STATUS_JSON = ROOT / "docs" / "reports" / "flagship-apps-status.json"
CONFORMANCE_JSON = ROOT / "docs" / "reports" / "stackage-914-conformance.json"
MATRIX_JSON = ROOT / "docs" / "reports" / "stackage-matrix-runs.json"
REAL_BUILDS_TOOL = ROOT / "scripts" / "run_flagship_real_builds.py"
RENDER_FLAGSHIP = ROOT / "scripts" / "render_flagship_dashboard.py"
COMPILER_VARIANTS = ROOT / "scripts" / "compiler_variants.py"
NATIVE_DEPS_TRIAD = ROOT / "tests" / "foundation" / "test_flagship_native_deps_triad.py"

OVERLAY_MARKER = "iohkNix.overlays.crypto"
ABSENT_OFFLINE_MARKER = "absent-offline"
REFUSED_PREFIXES = ("/opt/homebrew", "/usr/local", "/usr/lib")
MUTABLE_TOKENS = ("brew install", "apt-get install", "curl | sh")
_PURE_APPS = frozenset({"alex", "happy", "hscolour", "ShellCheck"})
_CARDANO_TRIPLE_KEYS = ("blst", "secp256k1", "libsodium-vrf")
_STORE_RE = re.compile(r"^[a-z0-9]{32}-[A-Za-z0-9_.\-]+$")
_STORE_TOKEN_RE = re.compile(r"\b([a-z0-9]{32}-[A-Za-z0-9_.\-]+)\b")
_RECEIPT_RE = re.compile(
    r"[0-9a-f]{7,40}|\d[\d,]*\s*/\s*\d|dynamic:|live|verif|provenance"
    r"|sha-256|merkle|codeatoms|checks green|scrubbed|mach-o|\belf\b"
    r"|dwarf|S\d+",
    re.IGNORECASE)


def _read_text(path: Path) -> str | None:
    try:
        return path.read_text(encoding="utf-8")
    except OSError:
        return None


def _brace_block(text: str, start_marker: str) -> str | None:
    """Return the ``{...}`` block opened right after ``start_marker``."""
    idx = text.find(start_marker)
    if idx < 0:
        return None
    open_idx = text.find("{", idx + len(start_marker))
    if open_idx < 0:
        return None
    depth = 0
    for pos in range(open_idx, len(text)):
        char = text[pos]
        if char == "{":
            depth += 1
        elif char == "}":
            depth -= 1
            if depth == 0:
                return text[open_idx:pos + 1]
    return None


def flake_input_names(flake_text: str) -> set[str] | None:
    """Top-level ``inputs`` attribute names from ``flake.nix`` text."""
    block = _brace_block(flake_text, "inputs =")
    if block is None:
        return None
    names: set[str] = set()
    for match in re.finditer(
            r"^\s*([A-Za-z0-9_][\w-]*)\s*(?:\.|=\s*\{)", block, re.MULTILINE):
        names.add(match.group(1))
    return names


def flake_outputs_params(flake_text: str) -> set[str] | None:
    """Parameter names of the ``outputs = { ... }:`` lambda."""
    match = re.search(r"outputs\s*=\s*\{([^}]*)\}", flake_text)
    if match is None:
        return None
    return {part.strip() for part in match.group(1).split(",") if part.strip()}


def check_lock_integrity(lock: dict | None) -> list[str]:
    """Fail-closed ``flake.lock`` shape check (pure data, never raises)."""
    if not isinstance(lock, dict):
        return ["flake.lock is not a JSON object"]
    problems: list[str] = []
    if lock.get("version") != 7:
        problems.append(f"flake.lock version is {lock.get('version')!r}, want 7")
    nodes = lock.get("nodes")
    if not isinstance(nodes, dict) or "root" not in nodes:
        return problems + ["flake.lock has no nodes.root"]
    root_inputs = nodes["root"].get("inputs", {})
    if not isinstance(root_inputs, dict):
        problems.append("flake.lock root.inputs is not an object")
        root_inputs = {}
    for name in root_inputs:
        if name not in nodes:
            problems.append(f"lock input {name!r} has no nodes entry")
    for name, node in nodes.items():
        if name == "root" or not isinstance(node, dict):
            continue
        locked = node.get("locked")
        if not isinstance(locked, dict):
            problems.append(f"lock node {name!r} has no locked attrs")
            continue
        for key in ("rev", "narHash"):
            if not locked.get(key) or not isinstance(locked.get(key), str):
                problems.append(f"lock node {name!r} lacks pinned {key}")
    return problems


def check_flake_lock_consistency(flake_text: str,
                                 lock: dict | None) -> list[str]:
    """``flake.nix`` inputs agree with the lockfile (and outputs bind them)."""
    problems: list[str] = []
    names = flake_input_names(flake_text)
    if names is None:
        return ["flake.nix has no parseable inputs block"]
    if not isinstance(lock, dict) or not isinstance(lock.get("nodes"), dict):
        return ["flake.lock is unreadable; cannot check consistency"]
    root_inputs = set(lock["nodes"]["root"].get("inputs", {}))
    for missing in sorted(names - root_inputs):
        problems.append(f"flake input {missing!r} missing from flake.lock")
    for extra in sorted(root_inputs - names):
        problems.append(f"lock root input {extra!r} missing from flake.nix")
    params = flake_outputs_params(flake_text)
    if params is None:
        problems.append("flake.nix has no parseable outputs lambda")
    else:
        for name in sorted(names):
            if name not in params:
                problems.append(f"flake input {name!r} not bound by outputs")
    return problems


def iohk_wiring_mode(flake_text: str, lock: dict | None) -> str:
    """``live`` when the lock pins ``iohk-nix``, else ``absent-offline``.

    The lockfile node is authoritative: comment/docs mentions of
    ``iohk-nix`` in ``flake.nix`` (the absent-offline deferral note) do
    not constitute a live pin.
    """
    del flake_text
    nodes = lock.get("nodes", {}) if isinstance(lock, dict) else {}
    if isinstance(nodes, dict) and "iohk-nix" in nodes:
        return "live"
    return "absent-offline"


def check_iohk_wiring(flake_text: str, lock: dict | None,
                      module_text: str | None) -> list[str]:
    """Exactly one consistent ``iohk-nix`` mode (never half-wired).

    Live mode requires the lock pin, the flake input, the outputs
    binding, and no ``iohkNix = null`` call sites. Absent-offline mode
    requires the documented deferral (``iohk-nix`` mentioned only in
    comments/docs, ``absent-offline`` recorded by the crypto module).
    """
    problems: list[str] = []
    if module_text is None:
        return ["nix/flagship-native-deps.nix is unreadable"]
    mode = iohk_wiring_mode(flake_text, lock)
    nodes = lock.get("nodes", {}) if isinstance(lock, dict) else {}
    if mode == "live":
        names = flake_input_names(flake_text) or set()
        if "iohk-nix" not in names:
            problems.append("live mode: flake.nix declares no iohk-nix input")
        if "iohk-nix" not in nodes:
            problems.append("live mode: flake.lock pins no iohk-nix node")
        params = flake_outputs_params(flake_text) or set()
        if "iohk-nix" not in params:
            problems.append("live mode: outputs does not bind iohk-nix")
        if "iohkNix = null" in flake_text:
            problems.append("live mode: flake.nix still passes iohkNix = null")
        if OVERLAY_MARKER not in module_text:
            problems.append("live mode: crypto module names no crypto overlay")
    else:
        if "iohk-nix" in nodes:
            problems.append("absent-offline mode: lock unexpectedly pins iohk-nix")
        if "iohk-nix" not in flake_text:
            problems.append("absent-offline mode: deferral is undocumented")
        if ABSENT_OFFLINE_MARKER not in module_text:
            problems.append("absent-offline mode: module records no marker")
        if OVERLAY_MARKER not in module_text:
            problems.append("absent-offline mode: module names no overlay schema")
    return problems


def _is_refusal_context(line: str) -> bool:
    """Mentions that declare a refusal are not provisioning."""
    stripped = line.strip()
    if stripped.startswith("#"):
        return True
    lowered = line.lower()
    return "refus" in lowered or "builtins.match" in line


def check_no_adhoc_refs(texts: dict[str, str | None]) -> list[str]:
    """Zero ad-hoc Homebrew/system/mutable provisioning (static).

    ``texts`` maps a label to file text (``None`` counts as a problem,
    never a crash). Refusal declarations and comments are mentions,
    not provisioning; anything else carrying a refused prefix or a
    mutable-install token fails closed.
    """
    problems: list[str] = []
    for label, text in texts.items():
        if text is None:
            problems.append(f"{label} is unreadable")
            continue
        for lineno, line in enumerate(text.splitlines(), 1):
            if _is_refusal_context(line):
                continue
            for prefix in REFUSED_PREFIXES:
                if prefix in line:
                    problems.append(
                        f"{label}:{lineno}: ad-hoc prefix {prefix!r} provisions")
            for token in MUTABLE_TOKENS:
                if token in line:
                    problems.append(
                        f"{label}:{lineno}: mutable token {token!r}")
    return problems


def check_crypto_schema(module_text: str | None) -> list[str]:
    """Cardano triple names the overlay; store paths stay well formed."""
    if module_text is None:
        return ["nix/flagship-native-deps.nix is unreadable"]
    problems: list[str] = []
    for key in _CARDANO_TRIPLE_KEYS:
        needle = '${cryptoProvenance}:' + key
        if needle not in module_text:
            problems.append(f"cardano triple member {key!r} is not overlay-pinned")
    if OVERLAY_MARKER not in module_text:
        problems.append("crypto module never names iohkNix.overlays.crypto")
    if "stock nixpkgs libsodium" not in module_text:
        problems.append("stock-nixpkgs-libsodium refusal is not recorded")
    for token in _STORE_TOKEN_RE.findall(module_text):
        name = token.split("-", 1)[1] if "-" in token else ""
        if not _STORE_RE.match(token):
            problems.append(f"malformed store path {token!r}")
        elif not any(kind in name for kind in ("libsodium", "secp256k1", "blst")):
            problems.append(f"store path {token!r} names no crypto kind")
    pure = set(re.findall(
        r"([\w-]+)\s*=\s*\{\s*native\s*=\s*\{\s*\};", module_text))
    if pure != set(_PURE_APPS):
        problems.append(f"pure apps {sorted(pure)} != {sorted(_PURE_APPS)}")
    return problems


def _ast_str_keys(path: Path, var: str) -> set[str] | None:
    """String keys of a top-level ``VAR = {...}`` dict literal via AST."""
    try:
        tree = ast.parse(path.read_text(encoding="utf-8"))
    except (OSError, SyntaxError):
        return None
    for node in ast.walk(tree):
        if not isinstance(node, ast.Assign):
            continue
        if not any(isinstance(t, ast.Name) and t.id == var for t in node.targets):
            continue
        if isinstance(node.value, ast.Dict):
            keys: set[str] = set()
            for key in node.value.keys:
                if isinstance(key, ast.Constant) and isinstance(key.value, str):
                    keys.add(key.value)
                else:
                    return None
            return keys
    return None


def _ast_str_tuple(path: Path, var: str) -> tuple[str, ...] | None:
    """Items of a top-level ``VAR = (...)`` string tuple via AST."""
    try:
        tree = ast.parse(path.read_text(encoding="utf-8"))
    except (OSError, SyntaxError):
        return None
    for node in ast.walk(tree):
        if not isinstance(node, ast.Assign):
            continue
        if not any(isinstance(t, ast.Name) and t.id == var for t in node.targets):
            continue
        if isinstance(node.value, (ast.Tuple, ast.List)):
            items: list[str] = []
            for elt in node.value.elts:
                if isinstance(elt, ast.Constant) and isinstance(elt.value, str):
                    items.append(elt.value)
                else:
                    return None
            return tuple(items)
    return None


def _load_variants() -> tuple[str, ...] | None:
    """Canonical variant keys from ``scripts/compiler_variants.py``."""
    try:
        spec = importlib.util.spec_from_file_location(
            "crypto_flake_triad_variants", str(COMPILER_VARIANTS))
        if spec is None or spec.loader is None:
            return None
        mod = importlib.util.module_from_spec(spec)
        sys.modules["crypto_flake_triad_variants"] = mod
        spec.loader.exec_module(mod)
        return tuple(mod.VARIANT_ORDER)
    except Exception:
        return None


def check_dashboard_inputs() -> list[str]:
    """Dashboard app/variant inputs agree across tools and receipts."""
    problems: list[str] = []
    expected = _ast_str_tuple(RENDER_FLAGSHIP, "EXPECTED_APPS")
    pinned = _ast_str_keys(REAL_BUILDS_TOOL, "PINNED")
    if expected is None:
        problems.append("render_flagship_dashboard EXPECTED_APPS is not a literal")
    if pinned is None:
        problems.append("run_flagship_real_builds PINNED is not a literal")
    try:
        status_doc = json.loads(STATUS_JSON.read_text(encoding="utf-8"))
        status_apps = {a["name"] for a in status_doc.get("apps", [])
                       if isinstance(a, dict) and isinstance(a.get("name"), str)}
    except (OSError, ValueError, AttributeError):
        status_apps = set()
        problems.append("flagship-apps-status.json is unreadable")
    if expected is not None and pinned is not None:
        if set(expected) != (pinned - {"happy-lib"}):
            problems.append("EXPECTED_APPS != PINNED minus happy-lib")
    if expected is not None and set(expected) != status_apps:
        problems.append("EXPECTED_APPS != flagship-apps-status.json apps")
    variants = _load_variants()
    if variants is None or len(variants) != 10:
        problems.append("compiler_variants VARIANT_ORDER is not 10 keys")
    elif set(variants) != {"stock", "stock-stable-ghc", "ghc-ng-ncg",
                           "ghc-ng-llvm", "temurin-jar", "temurin-ncg",
                           "temurin-llvm", "graal-jar", "ghc-ng-wasmgc",
                           "ghc-ng-clr"}:
        problems.append("compiler_variants VARIANT_ORDER misses WasmGC/CLR keys")
    else:
        try:
            matrix_doc = json.loads(MATRIX_JSON.read_text(encoding="utf-8"))
            if set(matrix_doc.get("variants", [])) != set(variants):
                problems.append("stackage matrix variants != VARIANT_ORDER")
        except (OSError, ValueError, AttributeError):
            problems.append("stackage-matrix-runs.json is unreadable")
        try:
            conformance_doc = json.loads(
                CONFORMANCE_JSON.read_text(encoding="utf-8"))
            packages = conformance_doc.get("packages", [])
            if len(packages) != 71 or len({p.get("name") for p in packages
                                           if isinstance(p, dict)}) != 71:
                problems.append("stackage conformance is not 71 distinct packages")
        except (OSError, ValueError, AttributeError):
            problems.append("stackage-914-conformance.json is unreadable")
    return problems


def check_tracks_honesty(doc: dict | None) -> list[str]:
    """INV-TEST-005: no premature DONE; flagship stays decomposed."""
    if not isinstance(doc, dict) or not isinstance(doc.get("tracks"), list):
        return ["project-tracks.json has no tracks list"]
    problems: list[str] = []
    by_id: dict[str, dict] = {}
    for track in doc["tracks"]:
        if not isinstance(track, dict):
            problems.append("track entry is not an object")
            continue
        tid = track.get("id", "?")
        by_id[str(tid)] = track
        for key in ("title", "status", "priority", "prod_pct", "engine_pct"):
            if key not in track:
                problems.append(f"{tid}: missing {key}")
        for pct_key in ("prod_pct", "engine_pct"):
            value = track.get(pct_key)
            if not isinstance(value, (int, float)) or not 0 <= value <= 100:
                problems.append(f"{tid}: bad {pct_key}={value!r}")
        if track.get("status") == "DONE":
            if (track.get("prod_pct"), track.get("engine_pct")) != (100, 100):
                problems.append(f"{tid}: DONE without 100/100 pct")
            evidence = track.get("evidence", "")
            if not isinstance(evidence, str) or not evidence.strip():
                problems.append(f"{tid}: DONE without evidence")
            elif _RECEIPT_RE.search(evidence) is None:
                problems.append(f"{tid}: DONE evidence names no live receipt")
    flagship = by_id.get("flagship-apps")
    if flagship is None:
        problems.append("flagship-apps track is missing")
    else:
        if flagship.get("status") == "DONE":
            if (flagship.get("prod_pct"), flagship.get("engine_pct")) != (100, 100):
                problems.append("flagship-apps: DONE without 100/100 pct")
        else:
            missing = flagship.get("missing_to_100", [])
            cards = [c.get("id", "") for c in missing
                     if isinstance(c, dict)] if isinstance(missing, list) else []
            flagship_cards = [c for c in cards if c.startswith("flagship:")]
            if len(flagship_cards) < 9:
                problems.append("flagship-apps: fewer than 9 per-app cards")
    return problems


def _committed(flake_text: str | None = None,
               lock: dict | None = None,
               module_text: str | None = None) -> tuple[str, dict, str]:
    """Committed file contents (explicit overrides stay test-local)."""
    if flake_text is None:
        flake_text = _read_text(FLAKE_NIX) or ""
    if lock is None:
        try:
            lock = json.loads(FLAKE_LOCK.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            lock = {}
    if module_text is None:
        module_text = _read_text(CRYPTO_MODULE) or ""
    return flake_text, lock, module_text


class TestFlakeRegression(unittest.TestCase):
    def test_lock_integrity_on_committed_lockfile(self) -> None:
        _, lock, _ = _committed()
        self.assertEqual(check_lock_integrity(lock), [])

    def test_flake_lock_consistency_on_committed_files(self) -> None:
        flake_text, lock, _ = _committed()
        self.assertEqual(check_flake_lock_consistency(flake_text, lock), [])

    def test_iohk_wiring_single_mode_on_committed_files(self) -> None:
        flake_text, lock, module_text = _committed()
        self.assertEqual(iohk_wiring_mode(flake_text, lock), "absent-offline")
        self.assertEqual(check_iohk_wiring(flake_text, lock, module_text), [])

    def test_dangling_lock_input_fails(self) -> None:
        flake_text, lock, _ = _committed()
        lock = json.loads(json.dumps(lock))
        lock["nodes"]["root"]["inputs"]["phantom-dep"] = "phantom-dep"
        problems = check_flake_lock_consistency(flake_text, lock)
        self.assertTrue(any("phantom-dep" in p for p in problems), problems)

    def test_half_wired_iohk_fails(self) -> None:
        """Lock pin without flake input is half-wired and must fail."""
        flake_text, lock, module_text = _committed()
        lock = json.loads(json.dumps(lock))
        lock["nodes"]["iohk-nix"] = {
            "locked": {"rev": "0" * 40, "narHash": "sha256-" + "A" * 44,
                       "type": "github", "owner": "input-output-hk",
                       "repo": "iohk-nix"},
            "original": {"type": "github", "owner": "input-output-hk",
                         "repo": "iohk-nix"},
        }
        self.assertEqual(iohk_wiring_mode(flake_text, lock), "live")
        problems = check_iohk_wiring(flake_text, lock, module_text)
        self.assertTrue(problems, "half-wired iohk-nix must fail")

    def test_native_deps_triad_names_resolve(self) -> None:
        """Cross-file symbol drift (``PINNED_VERSIONS`` vs ``PINNED``).

        Before the fix the triad docstring named ``PINNED_VERSIONS``,
        which no assignment in ``run_flagship_real_builds.py`` defines;
        the predicate below failed on the pre-fix text and passes after.
        """
        text = NATIVE_DEPS_TRIAD.read_text(encoding="utf-8")
        pinned = _ast_str_keys(REAL_BUILDS_TOOL, "PINNED")
        self.assertIsNotNone(pinned)
        tokens = set(re.findall(r"``(PINNED[A-Z_]*)``", text))
        self.assertTrue(tokens, "triad names no PINNED* symbol")
        for token in tokens:
            self.assertEqual(
                _ast_str_keys(REAL_BUILDS_TOOL, token), pinned,
                f"{token} resolves to no assignment in run_flagship_real_builds.py")
        stale = text.replace("``PINNED``", "``PINNED_VERSIONS``")
        stale_tokens = set(re.findall(r"``(PINNED[A-Z_]*)``", stale))
        self.assertIn("PINNED_VERSIONS", stale_tokens)
        self.assertIsNone(_ast_str_keys(REAL_BUILDS_TOOL, "PINNED_VERSIONS"))


class TestFlakePositive(unittest.TestCase):
    def test_zero_adhoc_refs_in_flake_tree(self) -> None:
        texts = {
            "flake.nix": _read_text(FLAKE_NIX),
            "flake.lock": _read_text(FLAKE_LOCK),
        }
        for path in sorted(NIX_DIR.glob("*.nix")):
            texts[f"nix/{path.name}"] = _read_text(path)
        self.assertEqual(check_no_adhoc_refs(texts), [])

    def test_cardano_triple_names_overlay(self) -> None:
        _, _, module_text = _committed()
        self.assertEqual(check_crypto_schema(module_text), [])

    def test_tracks_honesty(self) -> None:
        try:
            doc = json.loads(TRACKS_JSON.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            doc = None
        self.assertEqual(check_tracks_honesty(doc), [])

    def test_dashboard_inputs_agree(self) -> None:
        self.assertEqual(check_dashboard_inputs(), [])


class TestFlakeNegative(unittest.TestCase):
    def test_usr_local_provisioning_refused(self) -> None:
        _, _, module_text = _committed()
        poisoned = module_text.replace(
            'gmp = nixpkgsLib "gmp";', 'gmp = "/usr/local/lib/libgmp";', 1)
        problems = check_no_adhoc_refs({"nix/flagship-native-deps.nix": poisoned})
        self.assertTrue(any("/usr/local" in p for p in problems), problems)

    def test_homebrew_provisioning_refused(self) -> None:
        problems = check_no_adhoc_refs(
            {"flake.nix": 'packages = [ "/opt/homebrew/lib/libz" ];'})
        self.assertTrue(any("/opt/homebrew" in p for p in problems), problems)

    def test_stock_nixpkgs_triple_repoint_refused(self) -> None:
        _, _, module_text = _committed()
        poisoned = module_text.replace(
            'blst = "${cryptoProvenance}:blst";', 'blst = "nixpkgs:blst";', 1)
        self.assertIn("cardano triple member 'blst' is not overlay-pinned",
                      check_crypto_schema(poisoned))

    def test_stock_libsodium_repoint_refused(self) -> None:
        _, _, module_text = _committed()
        poisoned = module_text.replace("stock nixpkgs libsodium", "nixpkgs libsodium")
        self.assertIn("stock-nixpkgs-libsodium refusal is not recorded",
                      check_crypto_schema(poisoned))

    def test_premature_done_refused(self) -> None:
        doc = {"tracks": [
            {"id": "flagship-apps", "title": "t", "status": "DONE",
             "priority": "DONE", "prod_pct": 10, "engine_pct": 85,
             "evidence": "probes only", "missing_to_100": []},
        ]}
        problems = check_tracks_honesty(doc)
        self.assertTrue(any("100/100" in p for p in problems), problems)
        self.assertTrue(any("live receipt" in p for p in problems), problems)

    def test_done_without_evidence_refused(self) -> None:
        doc = {"tracks": [
            {"id": "x", "title": "t", "status": "DONE", "priority": "DONE",
             "prod_pct": 100, "engine_pct": 100, "evidence": "  "},
        ]}
        self.assertTrue(check_tracks_honesty(doc))

    def test_unlocked_node_refused(self) -> None:
        lock = {"version": 7, "root": "root",
                "nodes": {"root": {"inputs": {"a": "a"}},
                          "a": {"original": {"type": "github"}}}}
        problems = check_lock_integrity(lock)
        self.assertTrue(any("no locked attrs" in p for p in problems), problems)

    def test_missing_files_fail_closed(self) -> None:
        self.assertIn("flake.lock is not a JSON object",
                      check_lock_integrity(None))
        self.assertIn("flake.nix has no parseable inputs block",
                      check_flake_lock_consistency("", {}))
        self.assertTrue(check_no_adhoc_refs({"flake.nix": None}))
        self.assertTrue(check_crypto_schema(None))
        self.assertTrue(check_iohk_wiring("", {}, None))
        self.assertTrue(check_tracks_honesty(None))


if __name__ == "__main__":
    unittest.main()
