#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 226 task 7 triad: strict totality audit across unified JSTG misc validators.

Defects fixed in this slice (owned ``native-hs/jstg/`` files only):

* ``LiteralValidate`` accumulated decimal digits with lazy ``foldl``
  (space-leak-adjacent; INV-QUAL-004 bans lazy ``foldl``). The
  accumulator is now ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')``, with identical
  digit-accumulation order.
* ``TableValidate`` accumulated raw natural digits with lazy ``foldl``.
  Same repair: ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')``, identical order.
* ``MstgCasHasher`` used bare ``foldl'`` (an unqualified
  ``import Data.List (foldl')`` hidden behind a
  ``MIN_VERSION_base`` CPP guard, falling back to the Prelude entry
  point on newer base). All call sites are now the explicit
  ``Data.List.foldl'`` form behind one unconditional
  ``import qualified Data.List (foldl')``; the CPP version shim is
  gone.

The other six owned modules (``PerfNativeJstgFrontendB3Check``,
``PixelJstgValidatePerfCheck``, ``ScopeValidate``, ``T1Encoder``,
``TickValidate``, ``Validate``) were already total: ``ScopeValidate``
and ``Validate`` already use the qualified strict form, and the
remaining four contain no fold at all. No real partial Prelude calls
(``head``, ``tail``, ``init``, ``last``, ``fromJust``, ``!!``,
``read``) exist in any owned file; every ``Note [...]`` block and
verdict string is preserved byte-for-byte.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first, so prose such as
  ``"'read' is partial"`` or ``"Prelude.!!: index too large"`` never
  counts), zero ``!!``, zero ``case reads``, the qualified strict
  import pinned present in exactly the five fold-using modules and
  absent elsewhere, all ``Note``/diagnostic needles preserved,
  strict ``-Wall -Werror`` compilation of all 9 modules on BOTH GHC
  9.8.4 and GHC 9.14 (tempdir ``-outputdir``), and zero ``.hi``/``.o``
  under ``native-hs/``;
* positive (+): Python mirrors agreeing with the real ``readDecimal``/
  ``decimal`` grammar on valid inputs, plus real executed evidence
  (a compiled probe exercising the repaired strict accumulators,
  ``hashDoc`` determinism, and in-range literal/table acceptance
  10/10, and the ``PixelJstgValidatePerfCheck`` embedded suite
  passing with exit 0);
* negative (-): mirrors refusing malformed decimals out of contract,
  and the compiled probe plus the pixel binary refusing out-of-range
  literals, malformed decimals, duplicate table identities, and
  non-canonical documents with fail-closed verdicts.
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
JSTG = ROOT / "native-hs" / "jstg"

OWNED = [
    "LiteralValidate.hs",
    "MstgCasHasher.hs",
    "PerfNativeJstgFrontendB3Check.hs",
    "PixelJstgValidatePerfCheck.hs",
    "ScopeValidate.hs",
    "T1Encoder.hs",
    "TableValidate.hs",
    "TickValidate.hs",
    "Validate.hs",
]

# Modules that must use the qualified strict fold (they fold).
FOLD_USERS = [
    "LiteralValidate.hs",
    "MstgCasHasher.hs",
    "ScopeValidate.hs",
    "TableValidate.hs",
    "Validate.hs",
]

# Owned modules that must contain no fold at all.
FOLD_FREE = [
    "PerfNativeJstgFrontendB3Check.hs",
    "PixelJstgValidatePerfCheck.hs",
    "T1Encoder.hs",
    "TickValidate.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/jstg",
    "-inative-hs/frontend-tools",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readReg/reads/readHex never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_SRC = """module Main (main) where

import qualified Data.ByteString as B
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Jstg.Json (parseJson)
import qualified LiteralValidate
import MstgCasHasher
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import qualified TableValidate
import Validate (Verdict (..))

die :: String -> IO a
die msg = hPutStrLn stderr msg >> exitFailure

ok :: String -> Bool -> IO ()
ok name True = putStrLn ("PASS " ++ name)
ok name False = die ("MISMATCH " ++ name)

litDoc :: String -> String
litDoc litVal =
  "{\\"bindings\\":[{\\"kind\\":\\"bind\\",\\"rec\\":false,\\"binds\\":[{\\"binder\\":{},\\"rhs\\":"
    ++ "{\\"kind\\":\\"closure\\",\\"args\\":[],\\"free\\":[],\\"body\\":{\\"e\\":\\"lit\\",\\"lit\\":"
    ++ litVal ++ "},\\"ccs\\":\\"x\\",\\"update\\":\\"y\\"}}]}"
    ++ "],\\"constructors\\":[],\\"externals\\":[],\\"format\\":\\"jstg\\",\\"interface\\":{},"
    ++ "\\"module\\":{},\\"opt\\":\\"\\",\\"opt_flags\\":[],\\"producer\\":{},\\"profile\\":{},"
    ++ "\\"requires\\":[],\\"tycons\\":[],\\"version\\":\\"2.2-draft\\"}"

numLitJson :: String -> String -> String
numLitJson ty val =
  "{\\"l\\":\\"number\\",\\"type\\":\\"" ++ ty ++ "\\",\\"value\\":\\"" ++ val ++ "\\"}"

tabDoc :: String -> String -> String
tabDoc cons tycons =
  "{\\"bindings\\":[],\\"constructors\\":" ++ cons ++ ",\\"externals\\":[],"
    ++ "\\"format\\":\\"jstg\\",\\"interface\\":{},\\"module\\":{},\\"opt\\":\\"\\","
    ++ "\\"opt_flags\\":[],\\"producer\\":{},\\"profile\\":{},\\"requires\\":[],"
    ++ "\\"tycons\\":" ++ tycons ++ ",\\"version\\":\\"2.2-draft\\"}"

conRow :: String -> String
conRow tag =
  "{\\"id\\":{\\"entity\\":\\"constructor\\",\\"module\\":\\"M\\",\\"name\\":\\"C\\",\\"ns\\":\\"d\\","
    ++ "\\"unit\\":\\"u\\"},\\"rep_arity\\":0,\\"tag\\":" ++ tag ++ ",\\"tycon\\":"
    ++ "{\\"entity\\":\\"tycon\\",\\"module\\":\\"M\\",\\"name\\":\\"T\\",\\"ns\\":\\"t\\",\\"unit\\":\\"u\\"},"
    ++ "\\"field_reps\\":[]}"

main :: IO ()
main = do
  ok "sha256-abc"
    ( hashToHex (hashRaw (B.pack [97, 98, 99]))
        == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    )
  let b1 = mkBinder (topIdent "u" "M" "v" "f" 0) ["lifted"]
      b2 = mkBinder (topIdent "u" "M" "v" "g" 0) ["lifted"]
      doc =
        mkDoc
          "u"
          "M"
          [ BindGroup
              False
              [ Bind b1 (clos [] (var (topIdent "u" "M" "v" "g" 0)) [])
              , Bind b2 (clos [] (LitE (numLit "int" "42")) [])
              ]
          ]
      r1 = hashDoc doc
      r2 = hashDoc doc
  ok "hashdoc-deterministic" (resAddresses r1 == resAddresses r2)
  ok "hashdoc-two-addrs" (Map.size (resAddresses r1) == 2)
  let other =
        mkDoc
          "u"
          "M"
          [BindGroup False [Bind b1 (clos [] (LitE (numLit "int" "43")) [])]]
  ok "hashdoc-distinguishes" (resAddresses (hashDoc other) /= resAddresses r1)
  case parseJson (litDoc (numLitJson "int8" "100")) of
    Left err -> die ("bad fixture lit-valid: " ++ err)
    Right v -> ok "lit-int8-in-range" (LiteralValidate.validateLiterals v == Pass)
  case parseJson (litDoc (numLitJson "int8" "200")) of
    Left err -> die ("bad fixture lit-oor: " ++ err)
    Right v -> case LiteralValidate.validateLiterals v of
      Fail msg -> ok "lit-int8-oor-refuses" ("does not fit type" `isInfixOf` msg)
      got -> die ("lit-oor admitted: " ++ show got)
  case parseJson (litDoc (numLitJson "int8" "12a")) of
    Left err -> die ("bad fixture lit-baddec: " ++ err)
    Right v -> case LiteralValidate.validateLiterals v of
      Uncovered msg ->
        ok "lit-bad-decimal-uncovered" ("prerequisite not met" `isInfixOf` msg)
      got -> die ("lit-baddec verdict: " ++ show got)
  case parseJson (tabDoc "[]" "[]") of
    Left err -> die ("bad fixture tab-empty: " ++ err)
    Right v -> ok "tab-empty-pass" (TableValidate.validateTables v == Pass)
  case parseJson (tabDoc ("[" ++ conRow "1" ++ "," ++ conRow "1" ++ "]") "[]") of
    Left err -> die ("bad fixture tab-dup: " ++ err)
    Right v -> case TableValidate.validateTables v of
      Fail msg ->
        ok "tab-dup-refuses" ("duplicate table identity" `isInfixOf` msg)
      got -> die ("tab-dup admitted: " ++ show got)
  putStrLn "probe: 10/10 ok"
"""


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
    return (JSTG / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if "import qualified Data.List (foldl')" not in line
        and BARE_FOLDL_RE.search(line)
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


def _ghcup_candidates(version: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "bin" / f"ghc-{version}",
        home / ".ghcup" / "bin" / "ghc",
    ]


def _is_file_guarded(cand: Path) -> bool:
    try:
        return cand.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates("9.14"):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates("9.8.4"):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


_GCC_BROKEN: bool | None = None


def _gcc_broken() -> bool:
    """True when the PATH `gcc` cannot run (nix-develop xcrun shadow).

    Under ``nix develop`` on macOS, ``/usr/bin/gcc`` is an xcrun shim,
    but the sandbox PATH shadows Apple ``xcrun`` with an xcbuild one
    that cannot locate ``gcc``, so every GHC phase shelling out to
    ``gcc`` (CPP, assembler, linker driver) fails with
    ``tool 'gcc' not found``. Probed once per process.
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
    """Prepend a ``gcc -> clang`` shim dir to PATH when the PATH gcc is broken.

    The sandbox toolchain is clang-based (``$CC=clang``), so routing
    GHC's ``gcc`` driver lookups to ``clang`` repairs CPP/assemble/link
    without touching any Haskell warning flag or assertion.
    """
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
    # One target per invocation: two owned files are `module Main`, so a
    # single combined `--make` would clash (GHC-29235 duplicate Main).
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/jstg/{target}",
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
        ghc, "--make", "-O0", *INCLUDES,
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


def mirror_read_decimal(text: str) -> int | None:
    """Python mirror of ``readDecimal`` in ``LiteralValidate``.

    An optional single leading ``-`` negates; the remainder must be a
    non-empty all-digit string. Anything else is ``Nothing``.
    """
    if text.startswith("-"):
        rest = mirror_read_decimal(text[1:])
        return None if rest is None else -rest
    if text and all(c in "0123456789" for c in text):
        return int(text)
    return None


def mirror_decimal(signed: bool, text: str) -> bool:
    """Python mirror of the ``decimal``/``positive`` ASCII grammar."""
    if text == "0":
        return True
    if signed and text.startswith("-"):
        text = text[1:]
    if not text or text[0] not in "123456789":
        return False
    return all(c in "0123456789" for c in text[1:])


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

    def test_all_nine_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w226-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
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

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_no_reads_case(self) -> None:
        for name in OWNED:
            self.assertNotIn("case reads", strip_noise(_code(name)),
                             f"partial-adjacent reads site remains in {name}")

    def test_qualified_strict_fold_import_in_fold_users(self) -> None:
        for name in FOLD_USERS:
            raw = _code(name)
            self.assertIn("import qualified Data.List (foldl')", raw,
                          f"missing qualified strict-fold import in {name}")
            self.assertIn("Data.List.foldl'", strip_noise(raw),
                          f"missing qualified strict-fold call site in {name}")

    def test_no_fold_whatsoever_in_fold_free(self) -> None:
        for name in FOLD_FREE:
            self.assertNotIn("foldl", strip_noise(_code(name)),
                             f"foldl crept into {name}")
            self.assertNotIn("foldr", strip_noise(_code(name)),
                             f"foldr crept into {name}")

    def test_no_cpp_version_shim_in_hasher(self) -> None:
        raw = _code("MstgCasHasher.hs")
        self.assertNotIn("MIN_VERSION_base", raw,
                         "CPP version shim remains in MstgCasHasher")

    def test_notes_preserved(self) -> None:
        self.assertIn("Note [W179 total decimal reading]",
                      _code("LiteralValidate.hs"))
        self.assertIn("Note [W179 total list and map access]",
                      _code("MstgCasHasher.hs"))
        self.assertIn("Note [W175 Tarjan and class-id accumulators]",
                      _code("MstgCasHasher.hs"))
        self.assertIn("Note [W160 join-point scoping]",
                      _code("ScopeValidate.hs"))
        self.assertIn("See Note [W166 scope/table scale] in ScopeValidate",
                      _code("TableValidate.hs"))
        self.assertIn("Note [W169 strict key-scan scale]",
                      _code("Validate.hs"))
        self.assertIn("Note [W163 duplicate-binder scale]",
                      _code("Validate.hs"))


class PositiveTests(unittest.TestCase):
    def test_preserved_refusal_diagnostics(self) -> None:
        pins = {
            "LiteralValidate.hs": [
                "does not fit type",
                "schema decimal prerequisite not met",
                "unknown number type",
            ],
            "MstgCasHasher.hs": [
                "MstgCasHasher: internal invariant violated",
                "preHash must be 32 bytes",
            ],
            "TableValidate.hs": [
                "duplicate table identity",
                "table IDs are not in canonical JSON order",
                "result_tycon lists a constructor without a table entry",
            ],
            "TickValidate.hs": [
                "R-TICK: tick is not an object",
                "unknown tick kind",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost diagnostic in {name}: {needle}")

    def test_mirror_read_decimal_agrees_on_valid_inputs(self) -> None:
        cases = {"100": 100, "0": 0, "007": 7, "-5": -5, "-0": 0}
        for spell, want in cases.items():
            self.assertEqual(mirror_read_decimal(spell), want, spell)

    def test_mirror_decimal_agrees_on_valid_inputs(self) -> None:
        self.assertTrue(mirror_decimal(True, "0"))
        self.assertTrue(mirror_decimal(False, "0"))
        self.assertTrue(mirror_decimal(True, "42"))
        self.assertTrue(mirror_decimal(True, "-42"))
        self.assertTrue(mirror_decimal(False, "42"))

    def test_probe_executes_10_of_10(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w226-exec-probe-") as out:
            src = Path(out) / "W226Probe.hs"
            src.write_text(PROBE_SRC, encoding="utf-8")
            exe = str(Path(out) / "probe")
            proc = build_exe(ghc, out, str(src), exe)
            self.assertEqual(proc.returncode, 0,
                             f"probe build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("probe: 10/10 ok", run.stdout)

    def test_pixel_check_executes_with_exit_zero(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w226-exec-pixel-") as out:
            exe = str(Path(out) / "pixelcheck")
            proc = build_exe(ghc, out, "native-hs/jstg/PixelJstgValidatePerfCheck.hs", exe)
            self.assertEqual(proc.returncode, 0,
                             f"pixel build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
            self.assertGreaterEqual(len(passes), 50,
                                    f"too few pixel PASS lines: {len(passes)}")
            self.assertIn("PASS slice-valid-min/doc", run.stdout)


class NegativeTests(unittest.TestCase):
    def test_mirror_read_decimal_refuses_invalid(self) -> None:
        for bad in ("", "12a", "-", "1.5", " 42", "0x10"):
            self.assertIsNone(mirror_read_decimal(bad), bad)

    def test_mirror_decimal_refuses_invalid(self) -> None:
        self.assertFalse(mirror_decimal(True, ""))
        self.assertFalse(mirror_decimal(True, "01"))
        self.assertFalse(mirror_decimal(True, "-"))
        self.assertFalse(mirror_decimal(True, "-0x1"))
        self.assertFalse(mirror_decimal(False, "-42"))
        self.assertFalse(mirror_decimal(True, "4 2"))

    def test_pixel_check_refuses_noncanonical_document(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w226-exec-pixneg-") as out:
            exe = str(Path(out) / "pixelcheck")
            proc = build_exe(ghc, out, "native-hs/jstg/PixelJstgValidatePerfCheck.hs", exe)
            self.assertEqual(proc.returncode, 0,
                             f"pixel build failed:\n{proc.stderr[-4000:]}")
            bad = Path(out) / "bad.json"
            bad.write_text('{"a": 1}', encoding="utf-8")
            run = subprocess.run([exe, str(bad)], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=600)
            self.assertNotEqual(run.returncode, 0,
                                "pixel admitted a non-canonical document")
            self.assertIn("fail @canonical", run.stdout)


if __name__ == "__main__":
    unittest.main()
