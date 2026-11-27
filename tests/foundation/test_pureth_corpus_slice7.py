# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the PureTH Slice 7 real-corpus qualification.

Slice 7 qualifies multi-module real-corpus ``deriveJSON`` (sum types
with field-label modifiers, tagged/untagged object encoding,
``omitNothingFields``) and ``makeLenses`` (polymorphic record lenses,
class-based ``makeClassy``, prism generation ``makePrisms``) through
``PureTH`` with zero ``iserv`` and zero ``IO``.

Regression: the polymorphic lens fix is the defect -- ``makeLenses``
used to type its combinators over the bare type constructor (``Box``),
dropping declared parameters; the Slice 7 probe pins the applied
``(Box a)`` signature, the report's generated-declaration matrix must
equal the live probe counts exactly, and a corrupt qualification report
fails closed with no green verdict. Driver corpus expansion stays
byte-deterministic.

Positive (+): valid corpus ``[d| ... |]`` declaration quotes expand
byte-identically to the expected AST through the real ``ghc-pure-th``
driver; every report corpus module gates clean and expands
deterministically; the ``-Wall -Werror`` Haskell probe compiled with
``ghc`` on ``PATH`` exercises modifiers, encodings, prisms, classy
generation, polymorphic lenses, and multi-module reification
(``slice7-probe: GREEN``); the committed ``pure-th-check`` acceptance
suite stays green (``>= 1225`` assertions, ``0`` failures, ``0`` skips).

Negative (-): impure ``runIO`` / ``qRunIO`` / filesystem / network /
clock / environment / ``unsafePerformIO`` / foreign-import /
unknown-quoter / non-deterministic splice attempts fail closed with an
explicit hermeticity error (gate category on stderr, nonzero exit, no
artifact). A truncated or schema-wrong report fails closed with no
verdict.

Zero-``iserv`` (``INV-COMP-006``): every live leg runs under a
``PATH`` whose only entries are logging toolchain shims and
``/nonexistent-poison``, then asserts the shim log stayed empty.
"""

from __future__ import annotations

import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = ROOT_DIR = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports" / "pureth-corpus-qualification.json"
DERIVE_SOURCE = ROOT / "native-hs" / "pure-th" / "PureThDerive.hs"
DRIVER = ROOT / ".build" / "native-cli" / "bin" / "ghc-pure-th"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "pure-th-check"

PURE = "hermetic: clean"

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

# The four corpus modules, mirrored byte-for-byte in the Haskell probe
# and in docs/reports/pureth-corpus-qualification.json.
CORPUS_SOURCES = {
    "Corpus.Payment": "data Payment = CardPay { cardNumber :: Int, cardCvv :: Int } | CashPay { cashAmount :: Int }",
    "Corpus.User": "data User = MkUser { userName :: Int, userAge :: Int }",
    "Corpus.Expr": "data Expr = Lit Int | Add Expr Expr",
    "Corpus.Box": "data Box a = MkBox { boxVal :: a, boxCount :: Int }",
}

MODULE_SHORT = {
    "Corpus.Payment": "Payment",
    "Corpus.User": "User",
    "Corpus.Expr": "Expr",
    "Corpus.Box": "Box",
}

# (label, unit source, exact expected stdout): byte-identical pins.
POSITIVE_CASES: list[tuple[str, str, str]] = [
    ("corpus-payment",
     "[d| data Payment = CardPay { cardNumber :: Int, cardCvv :: Int } | CashPay { cashAmount :: Int } |]",
     "data Payment  = CardPay{cardNumber :: Int,cardCvv :: Int}|CashPay{cashAmount :: Int} \n\n"),
    ("corpus-user",
     "[d| data User = MkUser { userName :: Int, userAge :: Int } |]",
     "data User  = MkUser{userName :: Int,userAge :: Int} \n\n"),
    ("corpus-expr",
     "[d| data Expr = Lit Int | Add Expr Expr |]",
     "data Expr  = Lit Int|Add Expr Expr \n\n"),
    ("corpus-box",
     "[d| data Box a = MkBox { boxVal :: a, boxCount :: Int } |]",
     "data Box a = MkBox{boxVal :: a,boxCount :: Int} \n\n"),
]

# (label, unit source, expected gate category on stderr): every refusal.
NEGATIVE_CASES: list[tuple[str, str, str]] = [
    ("runIO", "$(runIO x)", "CatRunIO"),
    ("qRunIO", "$(qRunIO x)", "CatRunIO"),
    ("runQ", "$(runQ x)", "CatRunIO"),
    ("readFile", "$(readFile x)", "CatFileIO"),
    ("socket", "$(socket x)", "CatNetworkIO"),
    ("clock", "$(getCurrentTime)", "CatClockIO"),
    ("getenv", "[| getEnv x |]", "CatEnvIO"),
    ("unsafe", "[| unsafePerformIO x |]", "CatUnsafePerform"),
    ("foreign-import", "[d| foreign import ccall f :: Int -> IO Int |]",
     "CatForeignImport"),
    ("unknown-quoter", "[evil|runIO now|]", "CatRunIO"),
    ("empty", "", "parse error"),
    ("unclosed-quasi", "[sql|select 1", "parse error"),
]


def _load_report(path: Path) -> dict:
    """Load and schema-check the qualification report (fail-closed)."""
    raw = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(raw, dict) or raw.get("schema") != 1:
        raise ValueError("not a slice 7 qualification report (schema)")
    corpus = raw.get("corpus")
    if not isinstance(corpus, list) or not corpus:
        raise ValueError("report carries no corpus modules")
    for entry in corpus:
        if not isinstance(entry, dict):
            raise ValueError("corpus entry must be an object")
        for key in ("module", "source", "decls", "derivations"):
            if key not in entry:
                raise ValueError("corpus entry missing " + key)
        if not isinstance(entry["derivations"], dict) or not entry["derivations"]:
            raise ValueError("corpus entry carries no derivations")
        for deriv, count in entry["derivations"].items():
            if not isinstance(count, int) or count <= 0:
                raise ValueError("derivation count must be a positive int")
    verification = raw.get("verification")
    if not isinstance(verification, dict):
        raise ValueError("report carries no verification block")
    check = verification.get("pure_th_check")
    if not isinstance(check, dict):
        raise ValueError("report carries no pure-th-check block")
    for key in ("assertions", "failures", "skips"):
        if not isinstance(check.get(key), int):
            raise ValueError("pure-th-check block missing " + key)
    if not isinstance(raw.get("hermeticity"), dict):
        raise ValueError("report carries no hermeticity block")
    return raw


SLICE7_PROBE = r"""-- Slice 7 corpus library probe (compiled -Wall -Werror).
module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import PureThAst
import PureThDerive
import PureThImpurityGate
import PureThParser
import PureThReify

note :: String -> Bool -> IO Bool
note _ True = return True
note label False = do
  hPutStrLn stderr ("FAIL: " ++ label)
  return False

paymentSrc :: String
paymentSrc = "data Payment = CardPay { cardNumber :: Int, cardCvv :: Int } | CashPay { cashAmount :: Int }"

userSrc :: String
userSrc = "data User = MkUser { userName :: Int, userAge :: Int }"

exprSrc :: String
exprSrc = "data Expr = Lit Int | Add Expr Expr"

boxSrc :: String
boxSrc = "data Box a = MkBox { boxVal :: a, boxCount :: Int }"

parseOrEmpty :: String -> [Dec]
parseOrEmpty s = case parseDecs s of
  Right ds -> ds
  Left _ -> []

corpusEnv :: ReifyEnv
corpusEnv = envFromDecs
  (parseOrEmpty paymentSrc ++ parseOrEmpty userSrc
    ++ parseOrEmpty exprSrc ++ parseOrEmpty boxSrc)

emitCount :: String -> String -> Either DeriveError [Dec] -> IO Bool
emitCount m d r = do
  let n = case r of
        Right ds -> length ds
        Left _ -> -1
  putStrLn ("COUNTS " ++ m ++ " " ++ d ++ " " ++ show n)
  note ("count " ++ m ++ " " ++ d) (n > 0)

main :: IO ()
main = do
  let payment = mkNameQ Nothing "Payment"
      user = mkNameQ Nothing "User"
      expr = mkNameQ Nothing "Expr"
      box = mkNameQ Nothing "Box"
      payOpts = JsonOptions (DropPrefix "card") LowerFirst TaggedObject False
  results <- sequence
    [ note "payment parses" (not (null (parseOrEmpty paymentSrc)))
    , note "user parses" (not (null (parseOrEmpty userSrc)))
    , note "expr parses" (not (null (parseOrEmpty exprSrc)))
    , note "box parses" (not (null (parseOrEmpty boxSrc)))
    , note "modifier id"
        (applyFieldModifier IdModifier "userName" == "userName")
    , note "modifier drop"
        (applyFieldModifier (DropPrefix "user") "userName" == "name")
    , note "modifier missing prefix"
        (applyFieldModifier (DropPrefix "card") "cashAmount" == "cashAmount")
    , note "modifier empty remainder"
        (applyFieldModifier (DropPrefix "user") "user" == "user")
    , note "modifier lower"
        (applyFieldModifier LowerFirst "CardPay" == "cardPay")
    , note "field label"
        (fieldLabelFor (DropPrefix "user") (mkNameQ Nothing "userName") == "name")
    , note "con tag"
        (conTagFor LowerFirst (mkNameQ Nothing "CardPay") == "cardPay")
    , note "key tagged" (sumEncodingKey TaggedObject False == "taggedObject")
    , note "key untagged omit"
        (sumEncodingKey UntaggedValue True == "untaggedValue+omitNothingFields")
    , note "default options"
        (defaultJsonOptions == JsonOptions IdModifier IdModifier TaggedObject False)
    , note "prism name"
        (nameBase (prismNameFor (mkNameQ Nothing "CardPay")) == "_CardPay")
    , note "classy name" (nameBase (classyNameFor box) == "HasBox")
    , case reify corpusEnv payment of
        Right (TyConI _) -> note "reify payment" True
        _ -> note "reify payment" False
    , case reify corpusEnv box of
        Right (TyConI _) -> note "reify box" True
        _ -> note "reify box" False
    , case deriveJSONWith payOpts corpusEnv payment of
        Right [toJ, parseJ, encJ] -> do
          let tr = renderDec toJ
              pr = renderDec parseJ
              er = renderDec encJ
          r1 <- note "payment card tag" ("\"cardPay{number,cvv}\"" `isInfixOf` tr)
          r2 <- note "payment cash tag" ("\"cashPay{cashAmount}\"" `isInfixOf` tr)
          r3 <- note "payment raw con gone" (not ("\"CardPay" `isInfixOf` tr))
          r4 <- note "payment raw field gone" (not ("{cardNumber" `isInfixOf` tr))
          r5 <- note "payment parse cash" ("\"cashPay{cashAmount}\"" `isInfixOf` pr)
          r6 <- note "payment enc name" ("jsonEncodingPayment" `isInfixOf` er)
          r7 <- note "payment enc key" ("\"taggedObject\"" `isInfixOf` er)
          r8 <- note "payment gate" (gatePassed (checkDecs (1, 1) [toJ, parseJ, encJ]))
          return (and [r1, r2, r3, r4, r5, r6, r7, r8])
        _ -> note "payment derives" False
    , case (deriveJSON corpusEnv expr, deriveJSONWith defaultJsonOptions corpusEnv expr) of
        (Right [t1, p1], Right [t2, p2, _]) -> do
          r1 <- note "agree toJSON" (renderDec t1 == renderDec t2)
          r2 <- note "agree parseJSON" (renderDec p1 == renderDec p2)
          return (r1 && r2)
        _ -> note "agree defaults" False
    , case deriveJSONWith defaultJsonOptions corpusEnv expr of
        Right [_, _, enc] ->
          note "omit off" ("\"taggedObject\"" `isInfixOf` renderDec enc
            && not ("omitNothing" `isInfixOf` renderDec enc))
        _ -> note "omit off derives" False
    , case deriveJSONWith defaultJsonOptions { optOmitNothingFields = True } corpusEnv expr of
        Right [_, _, enc] ->
          note "omit on" ("\"taggedObject+omitNothingFields\"" `isInfixOf` renderDec enc)
        _ -> note "omit on derives" False
    , case deriveJSONWith payOpts corpusEnv (mkNameQ Nothing "Nope") of
        Left _ -> note "deriveWith unknown fails" True
        Right _ -> note "deriveWith unknown fails" False
    , case makePrisms corpusEnv 7 (mkNameQ Nothing "Nope") of
        Left _ -> note "prisms unknown fails" True
        Right _ -> note "prisms unknown fails" False
    , case makeClassy corpusEnv 7 expr of
        Left (NotARecord _) -> note "classy sum fails" True
        _ -> note "classy sum fails" False
    , case makePrisms corpusEnv 42 expr of
        Right ds -> do
          r1 <- note "prism count" (length ds == 4)
          r2 <- note "prism names"
            (any (bindsName "_Lit") ds && any (bindsName "_Add") ds)
          r3 <- case [b | FunD n [Clause _ (NormalB b) _] <- ds, nameBase n == "_Add"] of
            [addBody] -> note "prism add con" ("Add" `isInfixOf` renderExp addBody)
            _ -> note "prism add body" False
          r4 <- note "prism gate" (gatePassed (checkDecs (1, 1) ds))
          return (r1 && r2 && r3 && r4)
        _ -> note "prisms derive" False
    , case makeClassy corpusEnv 42 box of
        Right [ClassD _ cn _ _ methods, InstanceD _ _ headT meths] -> do
          r1 <- note "classy name" (nameBase cn == "HasBox")
          r2 <- note "classy methods"
            (any (bindsName "lensBoxVal") methods && any (bindsName "lensBoxCount") meths)
          r3 <- note "classy head" ("HasBox" `isInfixOf` renderType headT)
          r4 <- note "classy gate"
            (gatePassed (checkDecs (1, 1) [ClassD [] cn [] [] methods, InstanceD Nothing [] headT meths]))
          return (r1 && r2 && r3 && r4)
        _ -> note "classy derives" False
    , case makeLenses corpusEnv 42 box of
        Right ds -> do
          r1 <- note "poly count" (length ds == 12)
          r2 <- note "poly triple"
            (any (bindsName "viewBoxVal") ds && any (bindsName "overBoxCount") ds)
          r3 <- case [t | SigD n t <- ds, nameBase n == "viewBoxVal"] of
            [vt] -> do
              putStrLn ("POLYSIG " ++ renderType vt)
              note "poly applied" ("(Box a)" `isInfixOf` renderType vt)
            _ -> note "poly sig" False
          r4 <- note "poly gate" (gatePassed (checkDecs (1, 1) ds))
          return (r1 && r2 && r3 && r4)
        _ -> note "poly lenses" False
    , emitCount "Payment" "deriveJSONWith" (deriveJSONWith payOpts corpusEnv payment)
    , emitCount "Payment" "makePrisms" (makePrisms corpusEnv 42 payment)
    , emitCount "User" "deriveJSONWith" (deriveJSONWith defaultJsonOptions corpusEnv user)
    , emitCount "User" "makeLenses" (makeLenses corpusEnv 42 user)
    , emitCount "User" "makeClassy" (makeClassy corpusEnv 42 user)
    , emitCount "Expr" "deriveJSONWith" (deriveJSONWith defaultJsonOptions corpusEnv expr)
    , emitCount "Expr" "makePrisms" (makePrisms corpusEnv 42 expr)
    , emitCount "Box" "deriveJSONWith" (deriveJSONWith defaultJsonOptions corpusEnv box)
    , emitCount "Box" "makeLenses" (makeLenses corpusEnv 42 box)
    , emitCount "Box" "makePrisms" (makePrisms corpusEnv 42 box)
    , emitCount "Box" "makeClassy" (makeClassy corpusEnv 42 box)
    ]
  if and results
    then putStrLn "slice7-probe: GREEN"
    else exitFailure
  where
    bindsName n d = case d of
      SigD m _ -> nameBase m == n
      FunD m _ -> nameBase m == n
      _ -> False
"""


_PROBE_CACHE: dict = {}


def _poisoned_env(shimdir: Path) -> dict:
    shimdir.mkdir(parents=True, exist_ok=True)
    log = shimdir / "shim.log"
    if log.exists():
        log.unlink()
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n" + 'echo "SHIM_HIT $0 $@" >> "' + str(log) + '"\n' + "exit 99\n",
            encoding="utf-8",
        )
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    env = {"PATH": str(shimdir) + ":/nonexistent-poison"}
    for key in ("HOME", "TMPDIR", "LANG", "LC_ALL", "TZ"):
        if key in os.environ:
            env[key] = os.environ[key]
    return env


def _shim_hits(shimdir: Path) -> int:
    log = shimdir / "shim.log"
    if not log.exists():
        return 0
    return len([line for line in log.read_text(encoding="utf-8").splitlines() if line.strip()])


def _ensure_binaries() -> None:
    if DRIVER.is_file() and CHECK_BIN.is_file():
        return
    raise AssertionError("missing PureTH binaries (.build/native-cli/bin/{ghc-pure-th,pure-th-check})")


def _pinned_ghc() -> str:
    ghc = shutil.which("ghc")
    assert ghc is not None, "no ghc on PATH (need pinned 9.14)"
    proc = subprocess.run(
        [ghc, "--version"], capture_output=True, text=True, timeout=120
    )
    assert "9.14" in (proc.stdout + proc.stderr), (
        "refusing non-9.14 ghc: " + (proc.stdout.strip() or proc.stderr.strip())
    )
    return ghc


def _run_probe() -> dict:
    """Compile (``-Wall -Werror``) and run the Slice 7 probe once; cache."""
    if "result" in _PROBE_CACHE:
        return _PROBE_CACHE["result"]
    ghc = _pinned_ghc()
    with tempfile.TemporaryDirectory(prefix="pureth-slice7-probe-") as tmp:
        workdir = Path(tmp)
        src = workdir / "Slice7Probe.hs"
        src.write_text(SLICE7_PROBE, encoding="utf-8")
        out = workdir / "slice7-probe"
        objdir = workdir / "obj"
        objdir.mkdir()
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-hide-all-packages", "-package", "base",
             "-inative-hs/pure-th", "-inative-hs/bcov2",
             "-inative-hs/mstg", "-inative-hs/jstg",
             str(src), "-outputdir", str(objdir), "-o", str(out)],
            capture_output=True, text=True, timeout=600, cwd=ROOT,
        )
        assert build.returncode == 0, (
            "probe must compile -Wall -Werror:\n" + build.stderr[-3000:])
        env = _poisoned_env(workdir / "shims")
        run = subprocess.run(
            [str(out)], capture_output=True, text=True,
            timeout=120, env=env, cwd=ROOT,
        )
        assert run.returncode == 0, "probe failed:\n" + run.stderr[-2000:]
        assert "slice7-probe: GREEN" in run.stdout, (
            "probe not green:\n" + run.stdout[-2000:] + run.stderr[-1000:])
        assert _shim_hits(workdir / "shims") == 0
        counts: dict[tuple[str, str], int] = {}
        polysig = ""
        for line in run.stdout.splitlines():
            if line.startswith("COUNTS "):
                _, module, deriv, raw = line.split(" ", 3)
                counts[(module, deriv)] = int(raw)
            elif line.startswith("POLYSIG "):
                polysig = line[len("POLYSIG "):]
        result = {"counts": counts, "polysig": polysig, "stdout": run.stdout}
        _PROBE_CACHE["result"] = result
        return result


class RegressionTest(unittest.TestCase):
    def test_report_sources_match_corpus_units(self):
        """The report records exactly the qualified corpus sources."""
        report = _load_report(REPORT)
        by_module = {entry["module"]: entry for entry in report["corpus"]}
        self.assertEqual(set(by_module), set(CORPUS_SOURCES),
                         "report corpus drifted from the qualified modules")
        for module, source in CORPUS_SOURCES.items():
            self.assertEqual(by_module[module]["source"], source,
                             module + " source drifted")
            self.assertEqual(by_module[module]["decls"], 1)

    def test_report_counts_match_live_probe(self):
        """The report matrix equals the live probe's generated counts."""
        report = _load_report(REPORT)
        probe = _run_probe()
        live = dict(probe["counts"])
        want: dict[tuple[str, str], int] = {}
        for entry in report["corpus"]:
            short = MODULE_SHORT[entry["module"]]
            for deriv, count in entry["derivations"].items():
                want[(short, deriv)] = count
        self.assertEqual(live, want,
                         "report matrix drifted from live derivation counts")

    def test_polymorphic_lens_fix_pinned(self):
        """The bare-``Box`` defect stays fixed: lenses mention ``(Box a)``."""
        derive = DERIVE_SOURCE.read_text(encoding="utf-8")
        self.assertIn("appliedTyCon", derive,
                      "appliedTyCon missing from PureThDerive")
        probe = _run_probe()
        self.assertIn("(Box a)", probe["polysig"],
                      "lens signature lost its applied parameter: "
                      + probe["polysig"])

    def test_hygiene_witness_in_source(self):
        """The corpus derivation rules exist in the shipped library."""
        derive = DERIVE_SOURCE.read_text(encoding="utf-8")
        for symbol in ("deriveJSONWith", "makePrisms", "makeClassy",
                       "FieldModifier", "SumEncoding", "JsonOptions",
                       "defaultJsonOptions", "applyFieldModifier",
                       "fieldLabelFor", "conTagFor", "sumEncodingKey",
                       "prismNameFor", "classyNameFor"):
            self.assertIn(symbol, derive,
                          symbol + " missing from PureThDerive")

    def test_report_verification_matches_live(self):
        """The report verification block equals a live poisoned run."""
        _ensure_binaries()
        report = _load_report(REPORT)
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-reg-") as tmp:
            env = _poisoned_env(Path(tmp) / "shims")
            proc = subprocess.run(
                [str(CHECK_BIN)], capture_output=True, text=True,
                timeout=300, env=env, cwd=ROOT,
            )
            self.assertEqual(proc.returncode, 0,
                             "pure-th-check failed:\n" + proc.stderr[-2000:])
            counts = {}
            for line in proc.stdout.splitlines():
                if line.startswith(("assertions:", "failures:", "skips:")):
                    key, _, value = line.partition(":")
                    counts[key] = int(value.strip())
            recorded = report["verification"]["pure_th_check"]
            self.assertEqual(counts["assertions"], recorded["assertions"])
            self.assertEqual(counts["failures"], recorded["failures"])
            self.assertEqual(counts["skips"], recorded["skips"])
            self.assertEqual(counts["failures"], 0)
            self.assertEqual(counts["skips"], 0)
            self.assertEqual(_shim_hits(Path(tmp) / "shims"), 0)

    def test_corpus_expansion_deterministic(self):
        """Corpus declaration quotes expand byte-identically."""
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-reg-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            probe = workdir / "payment.unit"
            probe.write_text("[d| " + CORPUS_SOURCES["Corpus.Payment"] + " |]",
                             encoding="utf-8")
            first = subprocess.run(
                [str(DRIVER), "--expand", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            second = subprocess.run(
                [str(DRIVER), "--expand", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            self.assertEqual(first.returncode, 0, first.stderr[-1000:])
            self.assertEqual(first.stdout, second.stdout,
                             "corpus expansion must be deterministic")
            self.assertEqual(_shim_hits(workdir / "shims"), 0)


class PositiveTest(unittest.TestCase):
    def test_valid_shapes_expand_identically(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-pos-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            for label, source, want in POSITIVE_CASES:
                probe = workdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                gate = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(gate.returncode, 0,
                                 label + " gate refused:\n" + gate.stderr)
                self.assertEqual(gate.stdout.strip(), PURE)
                expand = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(expand.returncode, 0,
                                 label + " expand failed:\n" + expand.stderr)
                self.assertEqual(expand.stdout, want,
                                 label + " expansion changed")
                again = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(expand.stdout, again.stdout,
                                 label + " must expand deterministically")
            self.assertEqual(_shim_hits(workdir / "shims"), 0,
                             "no shim may fire")

    def test_report_corpus_gates_clean_and_deterministic(self):
        """Every report corpus module gates clean through the driver."""
        _ensure_binaries()
        report = _load_report(REPORT)
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-pos-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            for entry in report["corpus"]:
                module = entry["module"]
                probe = workdir / (MODULE_SHORT[module] + ".unit")
                probe.write_text("[d| " + entry["source"] + " |]",
                                 encoding="utf-8")
                gate = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(gate.returncode, 0,
                                 module + " gate refused:\n" + gate.stderr)
                first = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                second = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(first.returncode, 0,
                                 module + " expand failed:\n" + first.stderr)
                self.assertEqual(first.stdout, second.stdout,
                                 module + " must expand deterministically")
                self.assertIn(MODULE_SHORT[module], first.stdout,
                              module + " expansion lost its type name")
            self.assertEqual(_shim_hits(workdir / "shims"), 0)

    def test_haskell_probe_wall_werror_green(self):
        """Slice 7 library shapes, compiled -Wall -Werror with ghc on PATH."""
        probe = _run_probe()
        report = _load_report(REPORT)
        live = dict(probe["counts"])
        want: dict[tuple[str, str], int] = {}
        for entry in report["corpus"]:
            short = MODULE_SHORT[entry["module"]]
            for deriv, count in entry["derivations"].items():
                want[(short, deriv)] = count
        self.assertEqual(live, want)
        self.assertIn("(Box a)", probe["polysig"])

    def test_pure_th_check_green_poisoned(self):
        _ensure_binaries()
        report = _load_report(REPORT)
        floor = int(report["verification"]["pure_th_check"]["assertions"])
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-check-") as tmp:
            env = _poisoned_env(Path(tmp) / "shims")
            proc = subprocess.run(
                [str(CHECK_BIN)], capture_output=True, text=True,
                timeout=300, env=env, cwd=ROOT,
            )
            self.assertEqual(proc.returncode, 0,
                             "pure-th-check failed:\n" + proc.stderr[-2000:])
            counts = {}
            for line in proc.stdout.splitlines():
                if line.startswith(("assertions:", "failures:", "skips:")):
                    key, _, value = line.partition(":")
                    counts[key] = int(value.strip())
            self.assertGreaterEqual(counts.get("assertions", -1), floor)
            self.assertEqual(counts.get("failures"), 0)
            self.assertEqual(counts.get("skips"), 0)
            self.assertEqual(_shim_hits(Path(tmp) / "shims"), 0)


class NegativeTest(unittest.TestCase):
    def test_impure_shapes_fail_closed_explicit(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-neg-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            for label, source, want in NEGATIVE_CASES:
                probe = workdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                proc = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertNotEqual(proc.returncode, 0, label + " must refuse")
                self.assertIn(want, proc.stderr + proc.stdout,
                              label + " must name " + want)
                self.assertTrue((proc.stderr + proc.stdout).strip(),
                                label + " must explain the refusal")
            # Non-determinism refuses deterministically: same verdict twice.
            probe = workdir / "clock.unit"
            probe.write_text("$(getCurrentTime)", encoding="utf-8")
            first = subprocess.run(
                [str(DRIVER), "--check-hermetic", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            second = subprocess.run(
                [str(DRIVER), "--check-hermetic", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            self.assertNotEqual(first.returncode, 0)
            self.assertEqual(first.stderr, second.stderr,
                             "refusal must be deterministic")
            self.assertEqual(_shim_hits(workdir / "shims"), 0,
                             "refusals must not exec shims")

    def test_hermeticity_refusal_count_matches_report(self):
        """Every negative probe refuses, and the count matches the report."""
        _ensure_binaries()
        report = _load_report(REPORT)
        self.assertEqual(report["hermeticity"]["refusals"], len(NEGATIVE_CASES))
        self.assertEqual(report["hermeticity"]["shim_invocations"], 0)

    def test_corrupt_report_fails_closed(self):
        """Truncated, empty, and schema-wrong reports yield no verdict."""
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-neg-") as tmp:
            workdir = Path(tmp)
            broken = [
                ("truncated", '{"corpus": [{"module": '),
                ("empty", ""),
                ("garbage", "not json at all"),
                ("wrong-schema", '{"schema": 2, "corpus": []}'),
                ("no-corpus", '{"schema": 1, "corpus": []}'),
            ]
            for label, content in broken:
                path = workdir / (label + ".json")
                path.write_text(content, encoding="utf-8")
                with self.assertRaises(ValueError, msg=label + " must refuse"):
                    _load_report(path)
            # A corrupt report never produces a green verification verdict.
            verdicts = []
            for label, _ in broken:
                try:
                    _load_report(workdir / (label + ".json"))
                    verdicts.append(label)
                except ValueError:
                    pass
            self.assertEqual(verdicts, [], "no verdict on corrupt input")


if __name__ == "__main__":
    unittest.main()
