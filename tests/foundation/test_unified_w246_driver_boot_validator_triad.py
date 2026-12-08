# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w246 (Goal 0005 / INV-QUAL-004): Driver Boot validation, census,
native-mint and sandbox strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of the 14 driver boot-validation modules
(``native-hs/driver/``):

* ``BootArchiveReuse``, ``BootCanonicalJson``,
  ``BootCanonicalJsonProbe``, ``BootEnvelopeCensus``,
  ``BootEnvelopeCensusProbe``, ``BootNativeGate``, ``BootNativeMint``,
  ``BootPhaseTiming``, ``BootValidation``, ``BootValidatorLaunch``,
  ``BootValidatorPolicyFile``, ``BootValidatorRun``,
  ``BootValidatorSandbox``, ``BootValidatorSnapshot``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile
  ``-outputdir`` per compiler, and the source scan finds zero
  partial-Prelude calls (``head``, ``tail``, ``init``, ``last``,
  ``fromJust``, bare ``read``, ``maximum``, ``minimum``,
  ``undefined``, ``error``), zero lazy ``foldl`` / bare ``foldl'``
  (which GHC 9.8.4 ``Prelude`` does not even export -- the slice uses
  explicit strict tail recursion and total pattern matches instead),
  and zero unsafe catch-alls. The audit names every ``JVal`` arm
  explicitly (the ``shape`` census names ``JNull``/``JBool``/``JNum``/
  ``JStr`` apart instead of a silent ``_`` default); the pinned base
  predates that explicit census while staying scanner-clean.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins real boot behavior
  (canonical decode/refusal, envelope census counters, sandbox
  policy/prefix, launch version argv, key/limit boundaries, validator
  identity/cap, timed-gap identity, launch argv, vacuous pure gate).
* negative (-): malformed inputs fail closed deterministically --
  negative/noncanonical canonical input, negative/misordered census
  limits, relative sandbox profiles, empty launch bindings, wrong
  gate validator, duplicate batch paths, width overflow -- and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "3a250b20773751535943d7c6687f1c68edfb54fd"

OWNED = [
    "BootArchiveReuse.hs",
    "BootCanonicalJson.hs",
    "BootCanonicalJsonProbe.hs",
    "BootEnvelopeCensus.hs",
    "BootEnvelopeCensusProbe.hs",
    "BootNativeGate.hs",
    "BootNativeMint.hs",
    "BootPhaseTiming.hs",
    "BootValidation.hs",
    "BootValidatorLaunch.hs",
    "BootValidatorPolicyFile.hs",
    "BootValidatorRun.hs",
    "BootValidatorSandbox.hs",
    "BootValidatorSnapshot.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# The three standalone tools are ``module Main`` entry points (their file
# stems are program names, not module names); every other owned module
# names itself after its file stem. Export-list and object-output
# expectations resolve through this mapping.
MAIN_PROGRAMS = frozenset({
    "BootCanonicalJsonProbe",
    "BootEnvelopeCensusProbe",
    "BootNativeMint",
})
MODULE_NAMES = {name: ("Main" if OWNED_NAMES[name] in MAIN_PROGRAMS
                       else OWNED_NAMES[name]) for name in OWNED}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (plan/NativePlanAuto behind SourceToJar,
# BoundedInput/Jstg.Json in jstg/, PipelineTiming in native-cli/).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 canonical empty object decodes",
    "R2 canonical ordered pair decodes",
    "R3 canonical null refuses",
    "R4 census empty object counters",
    "R5 census trailing refuses at offset",
    "R6 sandbox fixed policy",
    "R7 sandbox absolute prefix",
    "R8 launch version argv exact",
    "P1 canonical key boundary accepted",
    "P2 canonical key overflow refused",
    "P3 census exact limit accepted",
    "P4 validator identity and cap exact",
    "P5 timed gap identity",
    "P6 launch argv exact",
    "P7 pure gate vacuous pass",
    "N1 noncanonical canonical refuses",
    "N2 census negative limit refuses",
    "N3 sandbox shapes refused",
    "N4 launch bindings refused",
    "N5 gate and batch refused",
    "N6 census width overflow refused",
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # ``error`` is a partial Prelude landmine of its own (it throws
    # instead of returning): the audit below removes every code use.
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/driver/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


class W246Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 14 audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(DRIVER / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (DRIVER / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(MODULE_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(DRIVER / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R)."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(DRIVER / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_explicit_arms_pinned(self) -> None:
        """Regression: the census names every JVal arm explicitly."""
        text = (DRIVER / "BootCanonicalJsonProbe.hs").read_text(
            encoding="utf-8")
        for marker in ("JNull -> ([], 0)", "JBool _ -> ([], 0)",
                       "JNum _ -> ([], 0)", "JStr _ -> ([], 0)",
                       "JNull -> False", "JBool _ -> False",
                       "JNum _ -> False", "JStr _ -> False"):
            with self.subTest(marker=marker):
                self.assertIn(marker, text,
                              "explicit arm drift in BootCanonicalJsonProbe")

    def test_regression_pinned_base_lacks_explicit_arms(self) -> None:
        """Regression pin: the base census hides scalars behind ``_``."""
        base = _ancestor_blob("BootCanonicalJsonProbe.hs")
        for marker in ("JNull -> ([], 0)", "JNull -> False"):
            with self.subTest(marker=marker):
                self.assertNotIn(marker, base,
                                 "pinned base unexpectedly carries " + marker)

    def test_regression_pinned_base_scanner_clean(self) -> None:
        """Regression pin: the base already carries zero partials/folds."""
        for name in OWNED:
            with self.subTest(module=name):
                lines = _code_lines_of_text(_ancestor_blob(name))
                self.assertEqual(_partial_hits_lines(lines, name), [],
                                 "base partials in " + name)
                self.assertEqual(_fold_hits_lines(lines, name), [],
                                 "base folds in " + name)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "maximum", "minimum", "undefined", "error"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (DRIVER / name).read_text(encoding="utf-8")
            sites = re.findall(
                r"Left[\s(]|Right[\s(]|refuse|Nothing|throwIO", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

    def test_no_head_refs(self) -> None:
        """Pin discipline: no git invocation consults the moving ref."""
        src = Path(__file__).read_text(encoding="utf-8")
        doc_open = src.index('"""')
        doc_end = src.index('"""', doc_open + 3)
        code = src[doc_end + 3:]
        stripped = "\n".join(
            line for line in code.splitlines()
            if not line.lstrip().startswith("#"))
        moving = "HE" + "AD"
        self.assertNotIn(moving, stripped,
                         "moving ref consulted outside prose/comments")


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _toolchain_flags() -> list[str]:
    """Clang ``-pgm`` repair when ``gcc`` is absent from ``PATH``.

    ghcup GHC shells out to ``gcc`` for assembling and linking; on
    runners that only ship ``clang``, every strict leg below would
    fail with ``gcc: not found``. The repair pins the C toolchain
    programs to the discovered ``clang`` so the legs stay hermetic.
    When ``gcc`` is present (or neither tool exists) the strict
    command lines below are byte-identical to the unrepaired shape.
    """
    if shutil.which("gcc") is None:
        clang = shutil.which("clang")
        if clang is not None:
            return ["-pgmc", clang, "-pgma", clang,
                    "-pgml", clang, "-pgmP", clang]
    return []


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _strict_object_compile(ghc: str, names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    14-module sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    pgm = _toolchain_flags()
    for name in names:
        # In ``--make`` mode GHC derives the object path from the
        # *module* name, so the three ``module Main`` tools share one
        # ``Main.o`` slot (each compile still verifies independently).
        out = objdir / (MODULE_NAMES[name] + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS,
               *INCLUDE_DIRS, *pgm, "-c", "native-hs/driver/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + name)


def _native_artifacts() -> set[str]:
    found = set()
    for top in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in top.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: canonical
# decode/refusal, envelope census counters, sandbox policy/prefix,
# launch version argv, key/limit boundaries, validator identity/cap,
# timed-gap identity, launch argv, the vacuous pure gate, and every
# malformed-input refusal. Expected values are hand-computed,
# independent of the port.
PROBE_SRC = r"""module Main (main) where

import BootCanonicalJson (BootDecodeFailure (..), decodeBootCanonical)
import BootEnvelopeCensus
  ( Census (..), CensusFailure (..), CensusLimits (..), census )
import BootNativeGate
  ( BootNativeContext (..), BootNativeReceipt (..)
  , bootNativeCapMax, bootNativeValidatorId
  , checkBootReuse, gateAutomaticBoot )
import BootPhaseTiming (withBootGap)
import BootValidation (validateBootTexts)
import BootValidatorCli (pinnedContract)
import BootValidatorLaunch
  ( LaunchSpec (..), buildLaunchArgv, buildVersionArgv
  , validateLaunchSpec, validatorMainClass )
import BootValidatorSandbox (validatorReadOnlyPolicy, wrapValidatorArgv)
import Jstg.Json (JVal (..))
import PipelineTiming (Phase (BootJava), noTiming)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

limits :: Integer -> CensusLimits
limits value = CensusLimits
  { clRawCharacters = value
  , clTokens = value
  , clValueNodes = value
  , clContainerDepth = value
  , clContainerWidth = value
  , clDecodedStringCharacters = value
  , clTotalDecodedCharacters = value
  }

emptyCensus :: Census
emptyCensus = Census
  { cRawCharacters = 2
  , cTokens = 2
  , cValueNodes = 1
  , cObjectKeys = 0
  , cMaxContainerDepth = 1
  , cMaxContainerWidth = 0
  , cMaxKeyCharacters = 0
  , cTotalKeyCharacters = 0
  , cMaxValueStringCharacters = 0
  , cTotalValueStringCharacters = 0
  }

fixedPolicy :: String
fixedPolicy = unlines
  [ "(version 1)"
  , "(allow default)"
  , "(deny network*)"
  , "(deny file-write*)"
  ]

key64 :: String
key64 = replicate 64 'a'

goodContext :: BootNativeContext
goodContext = BootNativeContext
  { nativeContextSchema = JNull
  , nativeContextCap = 16
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "tool"
  , nativeContextProfile = "profile"
  , nativeContextDependencies = ["dep"]
  }

badContext :: BootNativeContext
badContext = goodContext { nativeContextValidator = "foreign-validator" }

launch :: LaunchSpec
launch = LaunchSpec
  { launchJava = "/pinned/java"
  , launchMaxHeap = "1g"
  , launchClasspath = ["/bound/compiler.jar", "/bound/engine.jar"]
  }

main :: IO ()
main = do
  r1 <- check "R1 canonical empty object decodes"
    (decodeBootCanonical "{}" == Right (JObj []))
  r2 <- check "R2 canonical ordered pair decodes"
    (decodeBootCanonical "{\"a\":0}" == Right (JObj [("a", JNum "0")]))
  r3 <- check "R3 canonical null refuses"
    (isLeft (decodeBootCanonical "null"))
  r4 <- check "R4 census empty object counters"
    (census (limits 10) "{}" == Right emptyCensus)
  r5 <- check "R5 census trailing refuses at offset"
    (census (limits 100) "nullx"
      == Left (SyntaxFailure 4 "trailing JSON input"))
  r6 <- check "R6 sandbox fixed policy"
    (validatorReadOnlyPolicy == fixedPolicy)
  r7 <- check "R7 sandbox absolute prefix"
    (wrapValidatorArgv "/p.sb" ["/bin/java"]
      == Right ["/usr/bin/sandbox-exec", "-f", "/p.sb", "/bin/java"])
  r8 <- check "R8 launch version argv exact"
    (buildVersionArgv launch
      == [ "/pinned/java", "-Xmx1g", "-cp"
         , "/bound/compiler.jar:/bound/engine.jar"
         , validatorMainClass, "--version" ]
      && validatorMainClass == "ghcjvm.compiler.driver.ValidatorCli")
  p1 <- check "P1 canonical key boundary accepted"
    (decodeBootCanonical ("{\"" ++ key64 ++ "\":0}")
      == Right (JObj [(key64, JNum "0")]))
  p2 <- check "P2 canonical key overflow refused"
    (case decodeBootCanonical ("{\"" ++ replicate 65 'a' ++ "\":0}") of
      Left (BootLimit _ name observed bound) ->
        name == "key_characters" && observed == 65 && bound == 64
      _ -> False)
  p3 <- check "P3 census exact limit accepted"
    (census ((limits 100) { clTokens = 2 }) "{}" == Right emptyCensus)
  p4 <- check "P4 validator identity and cap exact"
    (bootNativeValidatorId
      == "validateBootTexts:FullValidation:barrier-order:Uncovered-fail-closed"
      && bootNativeCapMax == 16777216)
  timed <- withBootGap noTiming BootJava (pure "gap-ok")
  p5 <- check "P5 timed gap identity" (timed == "gap-ok")
  p6 <- check "P6 launch argv exact"
    (buildLaunchArgv launch (pinnedContract "/pinned/java" 250) ["/d.json"]
      == Right [ "/pinned/java", "-Xmx1g", "-cp"
               , "/bound/compiler.jar:/bound/engine.jar"
               , "ghcjvm.compiler.driver.ValidatorCli"
               , "--deadline-ms", "250", "/d.json" ])
  p7 <- check "P7 pure gate vacuous pass"
    (gateAutomaticBoot goodContext []
      == BootNativeValidated goodContext [])
  n1 <- check "N1 noncanonical canonical refuses"
    (isLeft (decodeBootCanonical "-1")
      && isLeft (decodeBootCanonical "[0,]")
      && isLeft (decodeBootCanonical "{\"b\":0,\"a\":1}"))
  n2 <- check "N2 census negative limit refuses"
    (census ((limits 10) { clTokens = -1 }) "{}"
      == Left (InvalidLimit "clTokens"))
  n3 <- check "N3 sandbox shapes refused"
    (isLeft (wrapValidatorArgv "profile.sb" ["/bin/java"])
      && isLeft (wrapValidatorArgv "/p.sb" []))
  n4 <- check "N4 launch bindings refused"
    (isLeft (validateLaunchSpec
        (LaunchSpec "" "1g" ["/bound/engine.jar"]))
      && isLeft (buildLaunchArgv launch
            (pinnedContract "/pinned/java" 0) ["/d.json"])
      && isLeft (buildLaunchArgv launch
            (pinnedContract "/pinned/java" 250) ["d.json"]))
  let refusedGate = case gateAutomaticBoot badContext [] of
        BootNativeRefused _ -> True
        BootNativeValidated _ _ -> False
  n5 <- check "N5 gate and batch refused"
    (refusedGate
      && not (checkBootReuse
            (BootNativeRefused ["stale"]) goodContext [("/a", "b")])
      && isLeft (validateBootTexts JNull [("/a", "x"), ("/a", "y")]))
  n6 <- check "N6 census width overflow refused"
    (census ((limits 100) { clContainerWidth = 1 }) "[1,2]"
      == Left (LimitFailure "clContainerWidth" 2 1))
  let results = [r1, r2, r3, r4, r5, r6, r7, r8,
                 p1, p2, p3, p4, p5, p6, p7,
                 n1, n2, n3, n4, n5, n6]
  if and results then exitSuccess else exitFailure
"""


class W246Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in ("9.8.4", "9.14.1"):
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the 14-module strict compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w246-driver-boot-total-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {}
        for version, ghc in cls.ghcs.items():
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            _strict_object_compile(ghc, OWNED, objdir, "GHC-" + version)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for version, ghc in cls.ghcs.items():
            probe_dir = cls.tmp / ("probe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w246-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS,
                   *INCLUDE_DIRS, *_toolchain_flags(),
                   str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name in OWNED:
            src = DRIVER / name
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_both_ghcs(self) -> None:
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                self.assertEqual(
                    self.probe_rc[version], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        version, self.probe_out[version][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[version])
                self.assertNotIn("FAIL ", self.probe_out[version])

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
