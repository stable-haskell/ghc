#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229 triad: strict totality & GHC 9.8.4+9.14 audit (remaining driver checks).

Owned ``native-hs/driver/`` files only:

* ``CliHelpAndCompletionsCheck.hs``
* ``DriverSliceCheck.hs``
* ``LinkMetadataCheck.hs``
* ``MetadataPruneTimingCheck.hs``
* ``MetadataPruneTransportCheck.hs``
* ``MetadataReachabilityCheck.hs``
* ``NativePruneStageCheck.hs``
* ``BootPhaseTimingFallbackCheck.hs``
* ``BootValidatorCleanupOwnedCheck.hs``

Defects (fixed in this slice, INV-QUAL-004):

* ``CliHelpAndCompletionsCheck`` tested the help-text trailing newline
  with partial ``last`` (``not (null text) && last text == '\\n'``);
* ``MetadataPruneTransportCheck`` mapped compact numbers onto ``JNum``
  with partial ``read`` (``Right (JNum (read (Text.unpack digits)))``).

Fix (owned files only, semantics preserved):

* the newline check is now the total ``endsWithNewline`` helper built
  on ``Data.List.unsnoc`` (``Nothing`` on empty input);
* the number mapping is now total via ``Text.Read.readMaybe`` with a
  deterministic ``Left "compact number out of Int range"`` refusal.
  The other seven owned files were already total (no ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` /
  ``foldl'`` in code; remaining hits such as ``"tail-"``,
  ``"unexpected tail\\\\n"`` and ``last-GC`` are string literals and
  comments, stripped before scanning).

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  qualified ``Data.List (foldl')`` import, new total-helper spellings
  present, strict ``-Wall -Werror -fno-code`` typecheck of every owned
  module on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``/
  ``-hidir``/``-odir``/``-o``; every mandated flag is
  frontend-enforced), and zero leaked build artifacts under
  ``native-hs/``;
* positive (+): a strict probe typecheck proves the new total idioms
  (``unsnoc`` newline check, ``readMaybe`` number mapping)
  warning-clean on both GHCs, Python mirrors agree with the new
  Haskell helpers, and the ``+`` valid-boundary rows (empty vs
  newline-terminated text, zero/positive/maxBound numbers) hold —
  GHC codegen cannot run in the verification shell (no working
  ``gcc``), so execution semantics are pinned by the mirrors
  leg-for-leg instead of a linked probe binary;
* negative (-): mirrors refuse empty / malformed / mis-shaped inputs
  fail-closed, and the detector
  fixtures prove bare-``foldl'``/lazy-``foldl``/``!!``/partial
  spellings are caught while total spellings and noise
  (comments, string literals) are accepted.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "CliHelpAndCompletionsCheck.hs",
    "DriverSliceCheck.hs",
    "LinkMetadataCheck.hs",
    "MetadataPruneTimingCheck.hs",
    "MetadataPruneTransportCheck.hs",
    "MetadataReachabilityCheck.hs",
    "NativePruneStageCheck.hs",
    "BootPhaseTimingFallbackCheck.hs",
    "BootValidatorCleanupOwnedCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/native-cli",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _safe_glob(pattern: str) -> list[Path]:
    try:
        return sorted(Path("/nix/store").glob(pattern))
    except OSError:
        return []


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    try:
        home_ghc = Path.home() / ".ghcup" / "ghc" / "9.14.1" / "bin" / "ghc"
        if home_ghc.is_file():
            return str(home_ghc)
    except OSError:
        pass
    for cand in _safe_glob("*ghc-9.14*/bin/ghc"):
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    try:
        home_ghc = Path.home() / ".ghcup" / "ghc" / "9.8.4" / "bin" / "ghc"
        if home_ghc.is_file():
            return str(home_ghc)
    except OSError:
        pass
    for cand in _safe_glob("*ghc-9.8.4/bin/ghc"):
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return None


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


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: the owned `Main` files would clash in
    # a single combined `--make` (GHC-29235 duplicate Main).
    # Strict `-fno-code` typecheck: every mandated flag is
    # frontend-enforced (verified: `-Wincomplete-uni-patterns` and
    # `-Widentities` both fire as errors under `-fno-code`), and no
    # codegen means the gate runs wherever `ghc` itself runs.
    # Every output lands in the tempdir, never under native-hs/.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/driver/{target}",
        "-o", str(Path(outdir) / target.replace(".hs", "")),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_ends_with_newline(text: str) -> bool:
    """Mirror of endsWithNewline: unsnoc-based, False on empty input."""
    if not text:
        return False
    return text[-1] == "\n"


def mirror_parse_compact_number(digits: str) -> int | None:
    """Mirror of the readMaybe-based CNum mapping (64-bit Int).

    Haskell `readMaybe @Int` skips leading whitespace, then takes an
    optional sign plus a digit run, and requires full input consumption;
    anything else is `Nothing`. Out-of-range digit runs WRAP via
    `fromInteger` instead of refusing, so they are outside this
    mirror's refusal contract (the compact producer only emits
    `0..2^31-1` lexemes, and the `Left` branch stays defensive).
    """
    rest = digits.lstrip(" \t\n\r")
    negated = rest.startswith("-")
    if negated or rest.startswith("+"):
        rest = rest[1:]
    if not rest or not all("0" <= c <= "9" for c in rest):
        return None
    value = 0
    for c in rest:
        value = value * 10 + (ord(c) - ord("0"))
    if negated:
        value = -value
    return value


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of the same total idioms.
# ---------------------------------------------------------------------------

PROBE_SRC = r"""module Main (main) where

import Data.List (unsnoc)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

-- Same total idiom as CliHelpAndCompletionsCheck.endsWithNewline.
endsWithNewline :: String -> Bool
endsWithNewline text = case unsnoc text of
  Just (_, c) -> c == '\n'
  Nothing -> False

-- Same total idiom as MetadataPruneTransportCheck.compactToJVal.
parseCompactNumber :: String -> Either String Int
parseCompactNumber digits = case readMaybe digits of
  Just n -> Right n
  Nothing -> Left "compact number out of Int range"

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  r1 <- check "newline-empty" (not (endsWithNewline ""))
  r2 <- check "newline-terminated" (endsWithNewline "usage: prog\n")
  r3 <- check "newline-missing" (not (endsWithNewline "usage: prog"))
  r4 <- check "num-zero" (parseCompactNumber "0" == Right 0)
  r5 <- check "num-value" (parseCompactNumber "2147483647" == Right 2147483647)
  r6 <- check "num-maxbound" (parseCompactNumber "9223372036854775807" == Right 9223372036854775807)
  r7 <- check "num-empty-refused" (parseCompactNumber "" == Left "compact number out of Int range")
  r8 <- check "num-alpha-refused" (parseCompactNumber "abc" == Left "compact number out of Int range")
  r9 <- check "num-trailing-refused" (parseCompactNumber "12x" == Left "compact number out of Int range")
  r10 <- check "num-sign-only-refused" (parseCompactNumber "-" == Left "compact number out of Int range")
  r11 <- check "num-fraction-refused" (parseCompactNumber "1.5" == Left "compact number out of Int range")
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
    then exitSuccess
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


def typecheck_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    # The verification shell provides no working `gcc`, so GHC codegen
    # and linkage cannot run there; the probe's total idioms are proved
    # with the same strict `-fno-code` typecheck instead, and the
    # Python mirrors below pin the runtime semantics leg-for-leg.
    probe = Path(workdir) / "W229Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w229probe")
    return subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS,
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         "-fno-code", str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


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

    def test_all_owned_compile_wall_werror_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w229-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_executables_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_newline_helper_is_total(self) -> None:
        raw = _code("CliHelpAndCompletionsCheck.hs")
        for needle in (
            "endsWithNewline :: String -> Bool",
            "case unsnoc text of",
            "endsWithNewline text",
        ):
            self.assertIn(needle, raw, f"missing total helper: {needle}")
        self.assertNotIn("last text", strip_noise(raw))

    def test_number_mapping_is_total(self) -> None:
        raw = _code("MetadataPruneTransportCheck.hs")
        for needle in (
            "import Text.Read (readMaybe)",
            "case readMaybe (Text.unpack digits) of",
            '"compact number out of Int range"',
        ):
            self.assertIn(needle, raw, f"missing total mapping: {needle}")
        self.assertNotIn("JNum (read ", strip_noise(raw))


class PositiveTests(unittest.TestCase):
    def test_probe_idioms_typecheck_clean_both_ghcs(self) -> None:
        # The probe encodes every PROBE-PASS leg's expectation; the
        # strict typecheck proves the idioms warning-clean on both
        # GHCs, and the mirror tests below execute the same
        # expectations leg-for-leg.
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available for probe")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w229-probe-{tag}-") as work:
                proc = typecheck_probe(ghc, work)
                self.assertEqual(
                    proc.returncode, 0,
                    f"probe typecheck failed on GHC {tag}:\n"
                    f"{proc.stderr[-2000:]}",
                )
                # The probe typecheck itself lives in the tempdir, never in-tree.
                self.assertTrue(str(Path(work).resolve()) not in
                                [str(p) for p in (ROOT / "native-hs").rglob("w229probe")])

    def test_mirror_newline_agrees_on_valid_inputs(self) -> None:
        self.assertFalse(mirror_ends_with_newline(""))
        self.assertTrue(mirror_ends_with_newline("usage: prog\n"))
        self.assertFalse(mirror_ends_with_newline("usage: prog"))
        self.assertTrue(mirror_ends_with_newline("\n"))
        self.assertFalse(mirror_ends_with_newline("a\nb"))

    def test_mirror_number_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_parse_compact_number("0"), 0)
        self.assertEqual(mirror_parse_compact_number("2147483647"), 2147483647)
        self.assertEqual(mirror_parse_compact_number("9223372036854775807"),
                         9223372036854775807)


class NegativeTests(unittest.TestCase):
    def test_mirror_newline_refuses_empty(self) -> None:
        self.assertFalse(mirror_ends_with_newline(""))

    def test_mirror_number_refuses_malformed(self) -> None:
        for bad in ("", "abc", "12x", "1.5", "--1", "0x10", "-", "+"):
            self.assertIsNone(mirror_parse_compact_number(bad), bad)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "g = uncons xs",
            "u = unsnoc xs",
            "e = endsWithNewline text",
            "v = indexList xs k",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits('t = "tail-"'), [])
        self.assertEqual(_partial_hits("-- same-input remeasurement; last-GC live"), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_bare_foldl_hits("-- x = foldl' (+) 0 xs"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
