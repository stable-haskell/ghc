#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 230 task: strict totality & GHC 9.8.4+9.14 compilation audit across
w230-03-unified-native-cli-source-to-jar (unified-ghc-single-binary
Goal 0037 / INV-QUAL-004) + triad.

Defects fixed in this slice (owned ``native-hs/native-cli/`` files only):

* ``SourceToJarLiveCheck.hs`` split the envelope observation window with
  partial ``head``/``tail`` (``Prelude.head: empty list`` /
  ``Prelude.tail: empty list`` on ``[]``). The split is now total
  ``Data.List.uncons`` (newly imported): it agrees with the old splice
  on every non-empty window -- the only shape the preceding ``not
  (null envLines)`` assertion admits -- and answers ``("", [])``
  instead of throwing on ``[]``, where the surrounding asserts still
  fail closed. See ``Note [W230 total envelope window]``.
* ``SourceToJarLiveCheck.hs`` pinned the trailing-newline installer
  SHA record with partial ``last`` (``Prelude.last: empty list`` on
  ``""``). The pin is now the total ``isNewlineTerminated`` helper: it
  agrees with ``(last s == '\\n')`` on every non-empty string and
  answers ``False`` on ``""`` instead of throwing. See
  ``Note [W230 total newline check]``.
* ``SourceToJarLiveCheck.hs`` counted observation-snapshot lines with
  partial ``Data.ByteString.last`` on the trailing byte (runtime-safe
  only because a ``BS.null`` guard ran first). The count is now a
  total ``BS.unsnoc`` case: it agrees with the old guards on every
  input -- including ``""``, which answers ``0`` through ``Nothing``
  -- and never throws. See ``Note [W230 total snapshot count]``.

The other seven owned modules were already total: none of the eight
files uses any fold (lazy ``foldl``, bare ``foldl'`` or ``foldr1``),
and no real partial Prelude calls (``head``, ``tail``, ``init``,
``last``, ``fromJust``, ``!!``, ``read``) exist anywhere else; every
remaining ``head``/``tail``/``last``/``read`` spelling lives in a
``--`` comment, a Python ``profileScript`` string, or a diagnostic
string. All ``Note [...]`` blocks and verdict/usage strings are
preserved byte-for-byte.

Triad layout (INV-QUAL-007):

* regression: zero lazy-``foldl``/bare-``foldl'``/``foldr1``/``fold``
  tokens, zero ``!!``, zero partial tokens and zero ``case reads``
  (comments and string/char literals stripped first, so prose such as
  the ``Note [W230 ...]`` discussion never counts), the ``uncons``
  import pinned present exactly once in ``SourceToJarLiveCheck.hs``
  and absent elsewhere, the three repaired equations pinned present
  and their partial predecessors pinned absent, all ``Note`` needles
  preserved;
* positive (+): Python mirrors agreeing with the real
  ``isNewlineTerminated``/``uncons``-window split/``unsnoc`` snapshot
  count on valid inputs, plus real executed evidence (a standalone
  probe compiled from the same total helpers, passing 16/16 on both
  GHCs) and preserved refusal-diagnostic needles;
* negative (-): mirrors refusing malformed inputs (empty window,
  unterminated/short records fail closed with no throw), and the
  ``.ghcup``/``/nix/store`` ``is_file``/``is_dir`` probes failing
  closed (``False``, never raising) on ``OSError`` shapes.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NATIVE_CLI = ROOT / "native-hs" / "native-cli"

OWNED = [
    "SourceToJarAutoPlanCheck.hs",
    "SourceToJarCliOutcomeCheck.hs",
    "SourceToJarCliPruneCheck.hs",
    "SourceToJarLiveCheck.hs",
    "SourceToJarLocalModuleCheck.hs",
    "SourceToJarOutcomeCheck.hs",
    "SourceToJarPairSidecarCheck.hs",
    "SourceToJarPruneCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

REAL_INCLUDES = [
    "-inative-hs/native-cli",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/jstg",
    "-inative-hs/plan",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Any foldl/foldr token (foldr1 included): none of the owned files folds.
FOLD_RE = re.compile(r"(?<![\w'])fold[lr]")
# Partial Prelude tokens (word-shaped; readFile/readIORef/readMaybe never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_SRC = """module Main (main) where

import Data.List (uncons)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- Same total helpers as SourceToJarLiveCheck (standalone copy).
isNewlineTerminated :: String -> Bool
isNewlineTerminated [] = False
isNewlineTerminated [c] = c == '\\n'
isNewlineTerminated (_ : cs) = isNewlineTerminated cs

splitWindow :: [String] -> (String, [String])
splitWindow envLines = case uncons envLines of
  Just pair -> pair
  Nothing -> ("", [])

countSnapshotLines :: BS.ByteString -> Int
countSnapshotLines bs = case BS.unsnoc bs of
  Nothing -> 0
  Just (_, 10) -> BS.count 10 bs
  Just _ -> BS.count 10 bs + 1

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = hPutStrLn stderr ("FAIL " ++ name) >> exitFailure

guardRecord :: String -> Bool
guardRecord sha = length sha == 65 && isNewlineTerminated sha

main :: IO ()
main = do
  check "split-multi" (splitWindow ["a", "b", "c"] == ("a", ["b", "c"]))
  check "split-single" (splitWindow ["only"] == ("only", []))
  check "split-empty" (splitWindow [] == ("", []))
  check "newline-lf" (isNewlineTerminated "\\n")
  check "newline-terminated" (isNewlineTerminated "abc\\n")
  check "newline-empty" (not (isNewlineTerminated ""))
  check "newline-unterminated" (not (isNewlineTerminated "abc"))
  check "newline-cr-only" (not (isNewlineTerminated "abc\\r"))
  check "newline-long-no-lf" (not (isNewlineTerminated (replicate 65 'a')))
  check "guard-good" (guardRecord (replicate 64 'a' ++ "\\n"))
  check "guard-short" (not (guardRecord (replicate 63 'a' ++ "\\n")))
  check "guard-no-lf" (not (guardRecord (replicate 65 'a')))
  check "count-empty" (countSnapshotLines BS.empty == 0)
  check "count-terminated" (countSnapshotLines (BS.pack [97, 10]) == 1)
  check "count-two-lines" (countSnapshotLines (BS.pack [97, 10, 98, 10]) == 2)
  check "count-partial" (countSnapshotLines (BS.pack [97, 10, 98]) == 2)
  putStrLn "probe: 16/16 ok"
"""


def strip_noise(src: str) -> str:
    """Drop string/char literals, block comments and line comments."""
    # String literals (escape-aware) first so comment markers and
    # apostrophes inside them can never confuse later passes.
    src = re.sub(r'"(?:\\.|[^"\\])*"', '""', src)
    # Char literals such as '\\n', '\\0', '/'.
    src = re.sub(r"'(?:\\.|[^'\\])*'", "''", src)
    # Nesting-aware {- ... -} removal (no block comments exist in the
    # owned files today; the scanner stays correct if one is added).
    out: list[str] = []
    depth = 0
    idx = 0
    while idx < len(src):
        pair = src[idx:idx + 2]
        if depth == 0 and pair == "{-":
            depth = 1
            idx += 2
        elif depth > 0 and pair == "{-":
            depth += 1
            idx += 2
        elif depth > 0 and pair == "-}":
            depth -= 1
            idx += 2
        elif depth > 0:
            idx += 1
        else:
            out.append(src[idx])
            idx += 1
    src = "".join(out)
    # Trailing -- line comments last.
    return "\n".join(re.sub(r"--.*$", "", line) for line in src.splitlines())


def _code(name: str) -> str:
    return (NATIVE_CLI / name).read_text(encoding="utf-8")


def _hits(raw: str, rx: re.Pattern[str]) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if rx.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _is_file_guarded(cand: Path) -> bool:
    try:
        return cand.is_file()
    except OSError:
        return False


def _is_dir_guarded(cand: Path) -> bool:
    try:
        return cand.is_dir()
    except OSError:
        return False


def _ghcup_candidates(binary: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "bin" / binary,
        home / ".ghcup" / "ghc" / "9.14.1" / "bin" / "ghc",
        home / ".ghcup" / "ghc" / "9.8.4" / "bin" / "ghc",
        home / ".ghcup" / "bin" / "ghc",
    ]


def _find_ghc(env_name: str, binary: str, nix_fragment: str) -> str | None:
    env = os.environ.get(env_name, "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates(binary):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob(nix_fragment))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc914() -> str | None:
    return _find_ghc("PINNED_GHC914", "ghc-9.14.1", "*ghc-9.14*/bin/ghc")


def find_ghc984() -> str | None:
    return _find_ghc("PINNED_GHC984", "ghc-9.8.4", "*ghc-9.8.4/bin/ghc")


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


_GCC_BROKEN: bool | None = None


def _gcc_broken() -> bool:
    """True when the PATH `gcc` cannot run (nix-develop xcrun shadow).

    Under ``nix develop`` on macOS, ``/usr/bin/gcc`` is an xcrun shim,
    but the sandbox PATH shadows Apple ``xcrun`` with an xcbuild one
    that cannot locate ``gcc``, so every GHC phase shelling out to
    ``gcc`` fails with ``tool 'gcc' not found``. Probed once per process.
    """
    global _GCC_BROKEN
    if _GCC_BROKEN is None:
        try:
            probe = subprocess.run(
                ["gcc", "--version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                text=True,
                timeout=60,
            )
            _GCC_BROKEN = probe.returncode != 0 or "not found" in probe.stdout
        except OSError:
            _GCC_BROKEN = True
    return _GCC_BROKEN


def _gcc_shim_env(outdir: str) -> dict[str, str] | None:
    """Prepend a ``gcc -> clang`` shim dir to PATH when PATH gcc is broken."""
    if not _gcc_broken():
        return None
    shim = Path(outdir) / "bintools"
    shim.mkdir(exist_ok=True)
    link = shim / "gcc"
    if not link.is_symlink():
        if link.exists():
            link.unlink()
        link.symlink_to(shutil.which("clang") or "clang")
    env = dict(os.environ)
    env["PATH"] = str(shim) + os.pathsep + env.get("PATH", "")
    return env


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS,
        *REAL_INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", str(Path(outdir) / "root"),
        "-fno-code",
        f"native-hs/native-cli/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
        env=_gcc_shim_env(outdir),
    )


def build_exe(ghc: str, outdir: str, src: str, exe: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", "-O0", *STRICT_FLAGS,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", exe, src,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=1200,
        env=_gcc_shim_env(outdir),
    )


def mirror_is_newline_terminated(text: str) -> bool:
    """Python mirror of ``isNewlineTerminated`` in SourceToJarLiveCheck."""
    if not text:
        return False
    if len(text) == 1:
        return text == "\n"
    return mirror_is_newline_terminated(text[1:])


def mirror_split_window(lines: list[str]) -> tuple[str, list[str]]:
    """Python mirror of the total ``uncons`` envelope-window split."""
    if not lines:
        return ("", [])
    return (lines[0], lines[1:])


def mirror_guard_record(sha: str) -> bool:
    """Python mirror of the 65-char trailing-newline record guard."""
    return len(sha) == 65 and mirror_is_newline_terminated(sha)


def mirror_count_snapshot_lines(data: bytes) -> int:
    """Python mirror of ``countSnapshotLines`` in SourceToJarLiveCheck."""
    if not data:
        return 0
    count = data.count(10)
    return count if data.endswith(b"\n") else count + 1


def _native_compiled_binaries() -> list[str]:
    """Executable-bit Mach-O/ELF files under native-hs (stray products)."""
    magic = {
        b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf",
        b"\xfe\xed\xfa\xce", b"\xce\xfa\xed\xfe",
        b"\xca\xfe\xba\xbe", b"\x7fELF",
    }
    strays = []
    for path in (ROOT / "native-hs").rglob("*"):
        if not path.is_file() or path.is_symlink():
            continue
        try:
            if not os.access(path, os.X_OK):
                continue
            with open(path, "rb") as handle:
                head = handle.read(4)
        except OSError:
            continue
        if head in magic:
            strays.append(str(path))
    return strays


class NegativeTests(unittest.TestCase):
    def test_mirror_newline_terminated_refuses(self) -> None:
        for bad in ("", "abc", "abc\r", "a" * 65, "a" * 64, "\r"):
            self.assertFalse(mirror_is_newline_terminated(bad), repr(bad))

    def test_mirror_guard_record_refuses(self) -> None:
        self.assertFalse(mirror_guard_record("a" * 65))
        self.assertFalse(mirror_guard_record("a" * 63 + "\n"))
        self.assertFalse(mirror_guard_record(""))
        self.assertFalse(mirror_guard_record("a" * 64 + "\r"))

    def test_mirror_split_window_empty_fails_closed(self) -> None:
        # Total: no shape throws; the empty window answers ("", []),
        # which the surrounding Haskell asserts reject loudly.
        self.assertEqual(mirror_split_window([]), ("", []))

    def test_mirror_count_snapshot_lines_total_edges(self) -> None:
        # Total: no shape throws (the old BS.last threw on b"");
        # a lone partial line still counts.
        self.assertEqual(mirror_count_snapshot_lines(b""), 0)
        self.assertEqual(mirror_count_snapshot_lines(b"a"), 1)
        self.assertEqual(mirror_count_snapshot_lines(b"\n\n\n"), 3)

    def test_guards_fail_closed_on_oserror(self) -> None:
        self.assertFalse(_is_file_guarded(Path("/nonexistent-w230-guard")))
        self.assertFalse(_is_dir_guarded(Path("/nonexistent-w230-guard")))
        # ENAMETOOLONG raises OSError from is_file/is_dir: the guards
        # answer False instead of raising.
        long = Path("/" + "x" * 5000)
        self.assertFalse(_is_file_guarded(long))
        self.assertFalse(_is_dir_guarded(long))

    def test_find_ghc_never_raises_on_oserror(self) -> None:
        os.environ["PINNED_GHC914"] = "/" + "x" * 5000
        os.environ["PINNED_GHC984"] = "/" + "x" * 5000
        try:
            find_ghc914()
            find_ghc984()
        finally:
            del os.environ["PINNED_GHC914"]
            del os.environ["PINNED_GHC984"]

    def test_no_compiled_binaries_under_native_hs(self) -> None:
        # Pre-existing .sh/.py scripts carry an exec bit but are text;
        # only Mach-O/ELF products count as stray build outputs.
        self.assertEqual(_native_compiled_binaries(), [])


class PositiveTests(unittest.TestCase):
    def test_preserved_refusal_diagnostics(self) -> None:
        pins = {
            "SourceToJarAutoPlanCheck.hs": [
                "UNRUN: --cases requires distinct names",
                "default public compile/link announcements",
                "no final output staging partials",
            ],
            "SourceToJarCliOutcomeCheck.hs": [
                "PUBLIC installed native CLI identity",
                "protected RX3-only normalizer source",
                "failed fresh creates no final JAR",
            ],
            "SourceToJarCliPruneCheck.hs": [
                "actual Darwin arm64 native Mach-O",
                "all successful/refused owned staging and atomic partials gone",
                "failed fresh public --prune leaves no final",
            ],
            "SourceToJarLiveCheck.hs": [
                "frozen 207-doc install with SHA-bound envelope",
                "failed fresh build creates no final JAR",
                "no descriptors leak across four real source-to-JAR stages",
            ],
            "SourceToJarLocalModuleCheck.hs": [
                "run the actual installed native CLI",
                "failed rebuild preserves prior successful JAR exactly",
                "missing helper",
            ],
            "SourceToJarOutcomeCheck.hs": [
                "actual pinned install profile",
                "fresh source-to-JAR build failed",
                "owned staging fully removed",
            ],
            "SourceToJarPairSidecarCheck.hs": [
                "SourceToJarPairSidecarCheck: ",
                " controls passed",
                "missing parent refuses without creating directories",
            ],
            "SourceToJarPruneCheck.hs": [
                "exact two frozen phase announcements",
                "installed planner executable and SHA record preserved",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost diagnostic in {name}: {needle}")

    def test_mirror_newline_terminated_agrees_on_valid(self) -> None:
        for good in ("\n", "a\n", "abc\n", "a" * 64 + "\n", "\n\n"):
            self.assertTrue(mirror_is_newline_terminated(good), repr(good))

    def test_mirror_guard_record_agrees_on_valid(self) -> None:
        self.assertTrue(mirror_guard_record("a" * 64 + "\n"))
        self.assertTrue(mirror_guard_record("0123456789abcdef" * 4 + "\n"))

    def test_mirror_split_window_agrees_on_valid(self) -> None:
        self.assertEqual(mirror_split_window(["a"]), ("a", []))
        self.assertEqual(
            mirror_split_window(["a", "b", "c"]), ("a", ["b", "c"])
        )

    def test_mirror_count_snapshot_lines_agrees_on_valid(self) -> None:
        self.assertEqual(mirror_count_snapshot_lines(b""), 0)
        self.assertEqual(mirror_count_snapshot_lines(b"a\n"), 1)
        self.assertEqual(mirror_count_snapshot_lines(b"a\nb\n"), 2)
        self.assertEqual(mirror_count_snapshot_lines(b"a\nb"), 2)

    def test_probe_executes_16_of_16_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} for execution gate")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w230-exec-probe-{tag}-") as tmp:
                src = str(Path(tmp) / "W230Probe.hs")
                Path(src).write_text(PROBE_SRC, encoding="utf-8")
                outdir = str(Path(tmp) / "obj")
                os.makedirs(outdir, exist_ok=True)
                exe = str(Path(tmp) / "probe")
                proc = build_exe(ghc, outdir, src, exe)
                self.assertEqual(proc.returncode, 0,
                                 f"probe build failed on GHC {tag}:\n{proc.stderr[-4000:]}")
                run = subprocess.run([exe], stdout=subprocess.PIPE,
                                     stderr=subprocess.PIPE, text=True, timeout=600)
                self.assertEqual(run.returncode, 0, run.stderr[-2000:])
                self.assertIn("probe: 16/16 ok", run.stdout)
                passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
                self.assertEqual(len(passes), 16,
                                 f"too few probe PASS lines on GHC {tag}: {len(passes)}")


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            hits = [ln for ln in _hits(_code(name), BARE_FOLDL_RE)
                    if "import qualified Data.List (foldl')" not in ln]
            self.assertEqual(hits, [], f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(name), LAZY_FOLDL_RE), [],
                             f"lazy foldl in {name}")

    def test_zero_any_fold(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(name), FOLD_RE), [],
                             f"fold token in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(name), PARTIAL_RE), [],
                             f"partial Prelude call in {name}")

    def test_no_reads_case(self) -> None:
        for name in OWNED:
            self.assertNotIn("case reads", strip_noise(_code(name)),
                             f"partial-adjacent reads site remains in {name}")

    def test_no_qualified_fold_import_anywhere(self) -> None:
        for name in OWNED:
            self.assertNotIn("import qualified Data.List (foldl')",
                             _code(name),
                             f"unneeded strict-fold import in {name}")

    def test_uncons_import_only_in_livecheck(self) -> None:
        # Bare Data.List uncons (the total Prelude-list repair). Qualified
        # uses such as C8.uncons in SourceToJarAutoPlanCheck.hs are a
        # different, already-total ByteString API and stay allowed.
        bare = re.compile(r"(?<![\w.'])uncons")
        for name in OWNED:
            raw = _code(name)
            if name == "SourceToJarLiveCheck.hs":
                self.assertIn(
                    "import Data.List (isInfixOf, isSuffixOf, stripPrefix, uncons)",
                    raw, "total uncons import missing in SourceToJarLiveCheck.hs")
            else:
                self.assertEqual(_hits(raw, bare), [],
                                 f"unexpected bare uncons in {name}")

    def test_repaired_equations_present(self) -> None:
        raw = _code("SourceToJarLiveCheck.hs")
        for needle in (
            "let (admissionLine, recheckLines) = case uncons envLines of",
            "Just pair -> pair",
            'Nothing -> ("", [])',
            "isNewlineTerminated :: String -> Bool",
            "isNewlineTerminated [] = False",
            "isNewlineTerminated [c] = c == '\\n'",
            "isNewlineTerminated (_ : cs) = isNewlineTerminated cs",
            "sha | length sha == 65 && isNewlineTerminated sha",
            "-- See Note [W230 total newline check].",
            "countSnapshotLines bs = case BS.unsnoc bs of",
            "Nothing -> 0",
            "Just (_, 10) -> BS.count 10 bs",
            "Just _ -> BS.count 10 bs + 1",
            "-- Note [W230 total snapshot count]",
        ):
            self.assertIn(needle, raw, f"repaired equation missing: {needle}")

    def test_partial_predecessors_absent(self) -> None:
        code = strip_noise(_code("SourceToJarLiveCheck.hs"))
        for needle in ("head envLines", "tail envLines", "last sha", "BS.last"):
            self.assertNotIn(needle, code,
                             f"partial predecessor remains: {needle}")

    def test_notes_present(self) -> None:
        raw = _code("SourceToJarLiveCheck.hs")
        self.assertIn("Note [W230 total envelope window]", raw)
        self.assertIn("Note [W230 total newline check]", raw)
        self.assertIn("Note [W230 total snapshot count]", raw)


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_eight_real_closure_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w230-strict-{tag}-") as tmp:
                for target in OWNED:
                    outdir = str(Path(tmp) / (target + ".obj"))
                    os.makedirs(outdir, exist_ok=True)
                    proc = run_ghc_strict(ghc, outdir, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
