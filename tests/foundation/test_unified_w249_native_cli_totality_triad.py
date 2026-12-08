#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for w249-04.

Owned scope: the six native-CLI totality modules

* ``native-hs/native-cli/JarMain.hs``
* ``native-hs/native-cli/NativeCliOptLevelCheck.hs``
* ``native-hs/native-cli/NativeCliPlanPairCheck.hs``
* ``native-hs/native-cli/NativeCliSaveJstgCheck.hs``
* ``native-hs/native-cli/NativeCliVerbosityCheck.hs``
* ``native-hs/native-cli/SourceToJarLocalModuleCheck.hs``

INV-QUAL-004 defect repaired here: ``NativeCliPlanPairCheck.hs`` used two
partial ``Prelude.error`` crash sites (``parsed = either error id ...`` and
the never-called prune-refusal announcer). Both are now total ``IO``
failures via ``ioError . userError`` with identical fail-closed
semantics. Every other owned file was already free of ``foldl`` /
``foldl'`` / partial-Prelude calls in non-comment, non-string code; the
static legs below pin that zero.

* regression: the pre-change ``HEAD`` blob still contains both ``error``
  sites and is flagged by the zero-partial scanner, while the repaired
  tree scans clean and compiles strict-clean.
* positive (``+``): all six owned closures compile clean under the
  strict gate on GHC 9.8.4 and GHC 9.14.1 (9.8.4 required everywhere;
  on non-darwin a missing 9.14.1 skips cleanly, on darwin it is
  required), and the linked probes execute live: the four light
  checkers self-check green, ``JarMain`` answers the pure
  ``--numeric-version`` probe, and the save-jstg checker runs its
  parser/refusal/positive legs inside an owned fixture dir.
* negative (``-``): malformed/boundary invocations fail closed
  (non-zero exit, no crash, no stray writes), the zero-partial /
  zero-fold / zero-leaked-artifact scans hold, and the ``-optl-lcrypto``
  helper fires only when a probe really links ``MstgCasHasher`` on a
  non-darwin host.
"""

from __future__ import annotations

import os
import platform
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NATIVE_CLI = ROOT / "native-hs" / "native-cli"

OWNED = [
    "native-hs/native-cli/JarMain.hs",
    "native-hs/native-cli/NativeCliOptLevelCheck.hs",
    "native-hs/native-cli/NativeCliPlanPairCheck.hs",
    "native-hs/native-cli/NativeCliSaveJstgCheck.hs",
    "native-hs/native-cli/NativeCliVerbosityCheck.hs",
    "native-hs/native-cli/SourceToJarLocalModuleCheck.hs",
]

# INV-QUAL-004 strict gate (both compilers).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Package closure mirroring the Makefile native-CLI seam stanzas plus
# ``containers`` (``PlanModel`` needs ``Data.Map.Strict``/``Data.Set``).
PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]

# Include closure mirroring NATIVE_SEAM_INCLUDES (ghcd last: JarMain
# consumes UnifiedCli, a pure classifier).
INCLUDES = [
    "-inative-hs/native-cli",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/driver",
    "-inative-hs/driver",
    "-inative-hs/ghcd",
]

# Shared per-compiler output dirs (reused across this test's compile
# steps so the 200-module closure builds once, then relinks).
OBJ984 = Path("/tmp/w249-04-obj-984")
OBJ914 = Path("/tmp/w249-04-obj-914")

# The localmodule probe is itself ``module Main`` like ``JarMain.hs``,
# so it builds in a suffixed dir to avoid clobbering the shared
# ``Main.o``/``Main.hi`` of the four-checker closure.
LOCAL_SUFFIX = "-localmodule"

# Pre-change markers: the two partial ``error`` sites this slot repairs.
OLD_PARSED_MARKER = "either error id . Cli.parseArgs"
OLD_ANNOUNCER_MARKER = 'error "prune refusal announced a child stage"'

# Partial/fold patterns, applied only to code with comments, string
# literals and character literals blanked. ``read`` excludes
# ``readMaybe``/``readFile``/``readIORef``; ``last``/``error`` inside
# string labels (``"last-wins-…"``, ``"-Werror=…"``) never reach the
# patterns because strings are blanked first.
PARTIAL_PATTERNS = [
    ("Data.List.foldl'", re.compile(r"Data\.List\.foldl'")),
    ("foldl'", re.compile(r"(?<![\w.'])foldl'(?![\w'])")),
    ("foldl", re.compile(r"(?<![\w.'])foldl(?![\w'])")),
    ("head", re.compile(r"(?<![\w.'])head(?![\w'])")),
    ("tail", re.compile(r"(?<![\w.'])tail(?![\w'])")),
    ("init", re.compile(r"(?<![\w.'])init(?![\w'])")),
    ("last", re.compile(r"(?<![\w.'])last(?![\w'])")),
    ("fromJust", re.compile(r"(?<![\w.'])fromJust(?![\w'])")),
    ("!!", re.compile(r"!!")),
    ("read", re.compile(r"(?<![\w.'])read(?![\w'])")),
    ("undefined", re.compile(r"(?<![\w.'])undefined(?![\w'])")),
    ("error", re.compile(r"(?<![\w.'])error(?![\w'])")),
]

COMPILE_TIMEOUT = 1200
PROBE_TIMEOUT = 120


def blank_noncode(text: str) -> str:
    """Blank comments, strings and char literals, keeping newlines."""
    out: list[str] = []
    i = 0
    n = len(text)
    state = "code"
    while i < n:
        c = text[i]
        two = text[i : i + 2]
        if state == "code":
            if two == "--" and (i + 2 >= n or text[i + 2] not in "!#$%&*+./<=>?@\\^|-~:"):
                # ``--`` starts a line comment unless it is an operator.
                state = "line"
                out.append("  ")
                i += 2
            elif two == "{-":
                state = "block"
                out.append("  ")
                i += 2
            elif c == '"':
                state = "str"
                out.append(" ")
                i += 1
            elif c == "'":
                # A prime is part of Haskell identifiers (``foldl'``,
                # ``x'``): only a ``'c'``/``'\e'`` shape is a character
                # literal. Anything else is ordinary code.
                char_rx = re.compile(r"'(?:\\.|[^'\\\n])'")
                char_hit = char_rx.match(text, i)
                if char_hit is not None:
                    out.append(" " * (char_hit.end() - i))
                    i = char_hit.end()
                else:
                    out.append(c)
                    i += 1
            else:
                out.append(c)
                i += 1
        elif state == "line":
            if c == "\n":
                state = "code"
                out.append(c)
            else:
                out.append(" ")
            i += 1
        elif state == "block":
            if two == "-}":
                state = "code"
                out.append("  ")
                i += 2
            else:
                out.append("\n" if c == "\n" else " ")
                i += 1
        elif state == "str":
            if c == "\\" and i + 1 < n:
                out.append("  ")
                i += 2
            elif c == '"':
                state = "code"
                out.append(" ")
                i += 1
            else:
                out.append("\n" if c == "\n" else " ")
                i += 1
    return "".join(out)


def scan_partials(source: str) -> list[tuple[int, str, str]]:
    """Return ``(line, name, text)`` hits in code only."""
    code = blank_noncode(source)
    hits: list[tuple[int, str, str]] = []
    for lineno, line in enumerate(code.splitlines(), start=1):
        for name, rx in PARTIAL_PATTERNS:
            if rx.search(line):
                hits.append((lineno, name, line.strip()))
    return hits


def _safe_isfile(path: Path) -> bool:
    """Fail-closed ``is_file``: ``OSError`` (Linux-9 stale mounts) is False."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Fail-closed ``rglob``: ``OSError`` (Linux-9 stale mounts) is empty."""
    try:
        return list(base.rglob(pattern))
    except OSError:
        return []


def _run_git(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", "-C", str(ROOT), *args],
        capture_output=True, text=True, timeout=60,
    )


def _worktree_differs(rel: str) -> bool:
    proc = _run_git("status", "--porcelain", "--", rel)
    if proc.returncode != 0:
        return True
    if proc.stdout.strip():
        return True
    staged = _run_git("diff", "--cached", "--quiet", "--", rel)
    return staged.returncode != 0


def head_source(rel: str, marker: str) -> str:
    """Pre-change content of ``rel`` from git history.

    Never bare ``HEAD:`` once committed: when the worktree differs,
    ``HEAD`` holds the pre-change blob; otherwise resolve the parent
    of the oldest commit that introduced ``marker``.
    """
    if _worktree_differs(rel):
        proc = _run_git("show", "HEAD:" + rel)
        if proc.returncode == 0 and proc.stdout:
            return proc.stdout
    changers = _run_git("log", "--format=%H", "-S", marker, "--", rel)
    shas = (changers.stdout or "").strip().split()
    if changers.returncode == 0 and shas:
        parent = _run_git("rev-parse", shas[-1] + "^")
        first = (parent.stdout or "").strip().split()
        if parent.returncode == 0 and first:
            blob = _run_git("show", first[0] + ":" + rel)
            if blob.returncode == 0 and blob.stdout:
                return blob.stdout
    fallback = _run_git("show", "HEAD:" + rel)
    if fallback.returncode == 0 and fallback.stdout:
        return fallback.stdout
    raise unittest.SkipTest(f"no git history for {rel}")


def resolve_ghc(version: str) -> str | None:
    """Locate ``ghc-<version>`` via PATH, ghcup, or ``ghcup whereis``."""
    binary = f"ghc-{version}"
    found = shutil.which(binary)
    if found is not None:
        return found
    ghcup_home = Path.home() / ".ghcup" / "bin" / binary
    if _safe_isfile(ghcup_home):
        return str(ghcup_home)
    ghcup = shutil.which("ghcup")
    if ghcup is not None:
        try:
            proc = subprocess.run(
                [ghcup, "whereis", "ghc", version],
                capture_output=True, text=True, timeout=60,
            )
        except OSError:
            return None
        if proc.returncode == 0:
            for line in (proc.stdout or "").splitlines():
                candidate = line.strip()
                if candidate.endswith(binary) and _safe_isfile(Path(candidate)):
                    return candidate
    return None


def closure_modules(roots: list[str]) -> set[str]:
    """BFS ``import`` closure of ``roots`` over the seam include dirs."""
    seen: set[str] = set()
    frontier = list(roots)
    import_rx = re.compile(r"^\s*import\s+(?:qualified\s+)?([A-Z][\w.']*)", re.M)
    while frontier:
        module = frontier.pop()
        if module in seen:
            continue
        seen.add(module)
        rel = module.replace(".", "/")
        for inc in INCLUDES:
            if not inc.startswith("-i"):
                continue
            for ext in (".hs", ".lhs"):
                candidate = ROOT / inc[2:] / (rel + ext)
                if _safe_isfile(candidate):
                    for found in import_rx.findall(
                        candidate.read_text(encoding="utf-8")
                    ):
                        if found not in seen:
                            frontier.append(found)
                    break
    return seen


def crypto_flags_for_closure(modules: set[str], plat: str) -> list[str]:
    """``-optl-lcrypto`` iff a probe links ``MstgCasHasher`` off-darwin."""
    if "MstgCasHasher" in modules and plat != "Darwin":
        return ["-optl-lcrypto"]
    return []


def needs_crypto(roots: list[str]) -> list[str]:
    """Mirror of the Makefile ``CAS_CRYPTO_LD`` for the owned closure."""
    return crypto_flags_for_closure(closure_modules(roots), platform.system())


CHECKERS = [
    ("NativeCliOptLevelCheck", "native-hs/native-cli/NativeCliOptLevelCheck.hs"),
    ("NativeCliPlanPairCheck", "native-hs/native-cli/NativeCliPlanPairCheck.hs"),
    ("NativeCliSaveJstgCheck", "native-hs/native-cli/NativeCliSaveJstgCheck.hs"),
    ("NativeCliVerbosityCheck", "native-hs/native-cli/NativeCliVerbosityCheck.hs"),
]


class UnifiedW249NativeCliTotalityTriadTests(unittest.TestCase):
    maxDiff = 6000

    @classmethod
    def tearDownClass(cls) -> None:
        for objdir in (OBJ984, OBJ914):
            shutil.rmtree(objdir, ignore_errors=True)
            shutil.rmtree(Path(str(objdir) + LOCAL_SUFFIX), ignore_errors=True)

    # -- static: zero partials in owned code ----------------------------

    def test_static_zero_partials_all_owned_files(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            hits = scan_partials(text)
            self.assertEqual(hits, [], f"partial/fold use in {rel}: {hits[:5]}")

    def test_static_zero_vacuous_scanner_self_check(self) -> None:
        bad_samples = [
            "f xs = foldl (+) 0 xs",
            "g xs = foldl' (+) 0 xs",
            "h xs = Data.List.foldl' (+) 0 xs",
            "i xs = head xs",
            "j xs = tail xs",
            "k xs = init xs",
            "l xs = last xs",
            "m x = fromJust x",
            "n xs = xs !! 0",
            "o s = read s :: Int",
            "p = undefined",
            "q = either error id e",
        ]
        flagged = 0
        for sample in bad_samples:
            hits = scan_partials(sample + "\n")
            self.assertNotEqual(hits, [], f"scanner vacuous on: {sample!r}")
            flagged += 1
        self.assertEqual(flagged, len(bad_samples))
        good_samples = [
            # Total tail-recursive strict walk.
            "totalSum xs = go 0 xs\n  where\n    go !acc [] = acc\n"
            "    go !acc (y : ys) = go (acc + y) ys\n",
            # Total helpers returning Maybe/Either and bounded defaults.
            "mhead (y : _) = Just y\nmhead [] = Nothing\n",
            "n = readMaybe s :: Maybe Int\n",
            "content <- readFile path\n",
            'label = "bare-O-last-wins"\n',
            'flag = "-Werror=<name>"\n',
            "-- head tail init last foldl read undefined in a comment\n",
            '"head tail init last foldl read undefined in a string"\n',
            "joined = intercalate sep parts\n",
            "ordered = sort xs\n",
        ]
        for sample in good_samples:
            self.assertEqual(
                scan_partials(sample), [],
                f"scanner false positive on: {sample!r}",
            )

    def test_static_export_lists_present(self) -> None:
        export_rx = re.compile(r"^module\s+\S+\s*\(", re.M)
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIsNotNone(
                export_rx.search(text),
                f"missing explicit export list (-Wmissing-export-lists): {rel}",
            )

    def test_static_no_leaked_artifacts(self) -> None:
        leaked: list[str] = []
        for base in (ROOT / "native-hs", ROOT / "tests"):
            for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
                leaked.extend(
                    str(p.relative_to(ROOT))
                    for p in _safe_glob(base, f"*{suffix}")
                )
        self.assertEqual(leaked, [], f"leaked build artifacts: {leaked[:10]}")

    # -- regression: the exact pre-change failure -----------------------

    def test_regression_planpair_error_sites(self) -> None:
        rel = "native-hs/native-cli/NativeCliPlanPairCheck.hs"
        try:
            old = head_source(rel, OLD_PARSED_MARKER)
        except unittest.SkipTest as exc:
            self.skipTest(str(exc))
            return
        # The history blob is the pre-fix content: both partial sites
        # present, total replacements absent.
        self.assertIn(OLD_PARSED_MARKER, old)
        self.assertIn(OLD_ANNOUNCER_MARKER, old)
        old_hits = scan_partials(old)
        old_names = sorted({name for _, name, _ in old_hits})
        self.assertIn("error", old_names, f"scanner misses pre-fix error: {old_hits}")
        self.assertGreaterEqual(len(old_hits), 2, f"expected both sites: {old_hits}")
        # The repaired tree keeps the loud failure but total.
        current = (ROOT / rel).read_text(encoding="utf-8")
        self.assertNotIn(OLD_PARSED_MARKER, current)
        self.assertNotIn(OLD_ANNOUNCER_MARKER, current)
        self.assertIn("ioError (userError", current)
        self.assertEqual(scan_partials(current), [])

    # -- positive: strict compile + live probes, both compilers ---------

    def _targets(self) -> list[tuple[str, str, Path]]:
        g984 = resolve_ghc("9.8.4")
        self.assertIsNotNone(g984, "ghc-9.8.4 required everywhere")
        assert g984 is not None
        targets = [("984", g984, OBJ984)]
        g914 = resolve_ghc("9.14.1")
        if g914 is None:
            if platform.system() == "Darwin":
                self.fail("ghc-9.14.1 required on darwin")
            else:
                print("SKIP ghc-9.14.1 absent on non-darwin", file=sys.stderr)
        else:
            targets.append(("914", g914, OBJ914))
        return targets

    def _build(self, ghc: str, objdir: Path, main_is: str | None,
               sources: list[str], binary: str) -> Path:
        objdir.mkdir(parents=True, exist_ok=True)
        out = objdir / binary
        roots = ["Main"] if main_is is None else [main_is, "Main"]
        cmd = [
            ghc, "--make",
            *STRICT_FLAGS,
            "-threaded", "-rtsopts",
            *PACKAGES,
            *INCLUDES,
            *needs_crypto(roots),
            *(["-main-is", main_is] if main_is is not None else []),
            *[str(ROOT / s) for s in sources],
            "-outputdir", str(objdir),
            "-o", str(out),
        ]
        proc = subprocess.run(
            cmd, capture_output=True, text=True, timeout=COMPILE_TIMEOUT,
            cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0,
                         f"strict compile failed ({binary}):\n" + proc.stderr[-4000:])
        self.assertTrue(out.exists(), f"no binary linked: {out}")
        return out

    def _run(self, binary: Path, args: list[str],
             cwd: Path | None = None) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(binary), *args], capture_output=True, text=True,
            timeout=PROBE_TIMEOUT, cwd=str(cwd or ROOT),
        )

    def _positive_round(self, tag: str, ghc: str, objdir: Path) -> dict[str, Path]:
        built: dict[str, Path] = {}
        for mod, src in CHECKERS:
            built[mod] = self._build(
                ghc, objdir, mod,
                [src, "native-hs/native-cli/JarMain.hs"],
                f"w249-04-{tag}-{mod}",
            )
        built["JarMain"] = self._build(
            ghc, objdir, None,
            ["native-hs/native-cli/JarMain.hs"], f"w249-04-{tag}-jarmain",
        )
        localdir = Path(str(objdir) + LOCAL_SUFFIX)
        built["SourceToJarLocalModuleCheck"] = self._build(
            ghc, localdir, None,
            ["native-hs/native-cli/SourceToJarLocalModuleCheck.hs"],
            f"w249-04-{tag}-localmodule",
        )
        # Live probes: the four light checkers self-check green.
        expectations = {
            "NativeCliOptLevelCheck": "controls passed",
            "NativeCliPlanPairCheck": "checks passed",
            "NativeCliSaveJstgCheck": None,  # needs an owned dir; run below
            "NativeCliVerbosityCheck": "controls passed",
        }
        for mod, tail in expectations.items():
            if tail is None:
                continue
            proc = self._run(built[mod], [])
            self.assertEqual(proc.returncode, 0,
                             f"{mod}@{tag} failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")
            self.assertIn(tail, proc.stdout)
        # Save-jstg probe runs its parser/refusal/positive legs inside one
        # exclusively created case dir under an already-canonical owned root.
        with tempfile.TemporaryDirectory(prefix="w249-04-savejstg-") as tmp:
            owned = os.path.realpath(tmp)
            proc = self._run(built["NativeCliSaveJstgCheck"], [owned])
            self.assertEqual(proc.returncode, 0,
                             f"save-jstg@{tag} failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")
        # JarMain pure probe: no install discovery, no compilation.
        proc = self._run(built["JarMain"], ["--numeric-version"])
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(proc.stdout, "0.1.0\n")
        return built

    def test_positive_strict_compile_and_probes_984(self) -> None:
        targets = self._targets()
        tag, ghc, objdir = next(t for t in targets if t[0] == "984")
        self._positive_round(tag, ghc, objdir)

    def test_positive_strict_compile_and_probes_914(self) -> None:
        targets = self._targets()
        rest = [t for t in targets if t[0] == "914"]
        if not rest:
            self.skipTest("ghc-9.14.1 absent on non-darwin")
            return
        tag, ghc, objdir = rest[0]
        self._positive_round(tag, ghc, objdir)

    # -- negative: fail-closed boundaries and helper gates --------------

    def _negative_round(self, tag: str, ghc: str, objdir: Path,
                        built: dict[str, Path]) -> None:
        # Unknown flags refuse with a non-zero exit, no crash trace
        # (probes like --numeric-version win before parsing, so the -O4
        # leg carries a source positional instead of a probe token).
        for args in (["--bogus-w249-flag"], ["-O4", "Main.hs"]):
            proc = self._run(built["JarMain"], args)
            self.assertNotEqual(proc.returncode, 0, f"admitted {args}@{tag}")
            self.assertNotIn("Prelude.", proc.stderr)
        # Save-jstg with no owned dir refuses before any IO.
        proc = self._run(built["NativeCliSaveJstgCheck"], [])
        self.assertNotEqual(proc.returncode, 0)
        self.assertNotIn("Prelude.", proc.stderr)
        # Localmodule with no args fails closed with its UNRUN usage line
        # (getArgs shape refusal), never a partial-function crash.
        proc = self._run(built["SourceToJarLocalModuleCheck"], [])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("UNRUN", proc.stderr)
        for token in ("Prelude.head", "Prelude.tail", "Prelude.last",
                      "Prelude.read", "Prelude.undefined", "Prelude.fromJust"):
            self.assertNotIn(token, proc.stderr)

    def test_negative_refusals_984(self) -> None:
        g984 = resolve_ghc("9.8.4")
        self.assertIsNotNone(g984, "ghc-9.8.4 required everywhere")
        assert g984 is not None
        built = self._positive_round("984", g984, OBJ984)
        self._negative_round("984", g984, OBJ984, built)

    def test_negative_refusals_914(self) -> None:
        g914 = resolve_ghc("9.14.1")
        if g914 is None:
            if platform.system() == "Darwin":
                self.fail("ghc-9.14.1 required on darwin")
            self.skipTest("ghc-9.14.1 absent on non-darwin")
            return
        built = self._positive_round("914", g914, OBJ914)
        self._negative_round("914", g914, OBJ914, built)

    def test_negative_crypto_helper_gates(self) -> None:
        # The owned closure never links MstgCasHasher: no crypto flag.
        self.assertNotIn("MstgCasHasher",
                         closure_modules(["Main", "NativeCliOptLevelCheck",
                                          "NativeCliPlanPairCheck",
                                          "NativeCliSaveJstgCheck",
                                          "NativeCliVerbosityCheck"]))
        self.assertEqual(
            needs_crypto(["Main", "NativeCliOptLevelCheck",
                          "NativeCliPlanPairCheck",
                          "NativeCliSaveJstgCheck",
                          "NativeCliVerbosityCheck"]), [])
        # The helper itself: synthetic casher linkage fires -optl-lcrypto
        # only off-darwin, matching the Makefile CAS_CRYPTO_LD rule.
        self.assertEqual(
            crypto_flags_for_closure({"MstgCasHasher"}, "Darwin"), [])
        self.assertEqual(
            crypto_flags_for_closure({"MstgCasHasher"}, "Linux"),
            ["-optl-lcrypto"])
        self.assertEqual(crypto_flags_for_closure({"Main"}, "Linux"), [])
