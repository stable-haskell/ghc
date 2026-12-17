#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w309 JSTG schema/scope/header audit.

Audit (pinned GHC 9.14 probe over the owned validators, plus
SchemaValidate vs the jsonschema oracle): version/format/profile
refusal, duplicate constructor/tycon-tag checks, and top-level
free-var rejection already refuse correctly. Defects: Binder/Scope
never shape-checked binder ``reps`` (Free did), none checked
top-level ``exported`` is boolean, Table never checked ``field_reps``
string elements nor con ``args`` array, Metadata never checked
con-rhs ``args`` array -- each passed malformed shapes reserved
for Uncovered by its own contract.
* regression: those exact mutations (Pass before the fix); positive
  (+): unmutated fixture and exact frame pass; negative (-): 2.4-draft,
  top free capture, duplicate constructor, bad frames all refuse.
"""
from __future__ import annotations

import copy, json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASE = json.loads((ROOT / "native-hs/jstg/fixtures/tables"
                   / "pos-collect-top-con-rhs.json").read_text(encoding="utf-8"))
PROBE = r"""
module Main (main) where
import qualified Data.ByteString as BS
import BinderValidate (validateBinders)
import FreeValidate (validateFree)
import HeaderValidate (validateHeader)
import Jstg.Json (parseJson)
import JstgTypecheck (checkBinaryFrame)
import MetadataValidate (validateMetadata)
import MstgAst (MstgModule (..))
import MstgCodec (freezeBinary)
import ScopeValidate (validateScope)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import TableValidate (validateTables)
import Validate (Verdict (..))
cls :: Verdict -> String
cls Pass = "pass"
cls (Fail _) = "fail"
cls (Uncovered _) = "uncovered"
tag :: Either String a -> String
tag (Right _) = "Right"
tag (Left _) = "Left"
main :: IO ()
main = do
  [path] <- getArgs
  raw <- withFile path ReadMode (\h -> hSetEncoding h utf8 >> hGetContents' h)
  case parseJson raw of
    Left e -> putStrLn ("parse=fail:" ++ e)
    Right doc -> do
      let b = freezeBinary (MstgModule "u" "M" "jvm" "2.2-draft" [] [] [] [] [] [])
      mapM_ putStrLn
        [ "header=" ++ cls (validateHeader doc), "binders=" ++ cls (validateBinders doc)
        , "scope=" ++ cls (validateScope doc), "free=" ++ cls (validateFree doc)
        , "tables=" ++ cls (validateTables doc), "metadata=" ++ cls (validateMetadata doc)
        , "frame-exact=" ++ tag (checkBinaryFrame b)
        , "frame-trailing=" ++ tag (checkBinaryFrame (b `BS.append` BS.singleton 0))
        , "frame-truncated=" ++ tag (checkBinaryFrame (BS.take (BS.length b - 1) b))
        , "frame-empty=" ++ tag (checkBinaryFrame BS.empty) ]
"""


def _ghc() -> str:
    ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
    if not ghc or not Path(ghc).exists():
        raise unittest.SkipTest("no pinned GHC (PINNED_GHC/ghc)")
    return ghc


class W309Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        d = Path(cls.tmp.name)
        (d / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        cmd = [_ghc(), "--make", "-Wall", "-Werror", "-hide-all-packages",
               "-package", "base", "-package", "bytestring", "-package", "containers",
               "-package", "array", "-i" + str(ROOT / "native-hs/jstg"),
               "-i" + str(ROOT / "native-hs/mstg"), str(d / "Probe.hs"),
               "-outputdir", str(d / "out"), "-o", str(d / "probe")]
        subprocess.run(cmd, check=True, capture_output=True, text=True, timeout=600, env=cls.env)
        cls.probe = str(d / "probe")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def verdicts(self, mutate) -> dict:
        doc = copy.deepcopy(BASE)
        mutate(doc)
        with tempfile.NamedTemporaryFile("w", suffix=".json", delete=False) as f:
            json.dump(doc, f, ensure_ascii=False, separators=(",", ":"))
            path = f.name
        out = subprocess.run([self.probe, path], capture_output=True, text=True, timeout=60, env=self.env)
        self.assertEqual(out.returncode, 0, out.stderr)
        return dict(line.split("=", 1) for line in out.stdout.strip().splitlines())

    def test_positive_fixture_and_frame(self) -> None:
        v = self.verdicts(lambda d: None)
        for k in ("header", "binders", "scope", "free", "tables", "metadata"):
            self.assertEqual(v[k], "pass", k)
        self.assertEqual(v["frame-exact"], "Right")

    def test_regression_shape_holes(self) -> None:
        b = lambda d: d["bindings"][0]["binds"][0]["binder"]  # noqa: E731
        v = self.verdicts(lambda d: b(d).update(reps="lifted"))
        self.assertEqual((v["binders"], v["scope"]), ("uncovered", "uncovered"))
        v = self.verdicts(lambda d: b(d).update(exported="yes"))
        self.assertEqual((v["binders"], v["scope"], v["free"]), ("uncovered",) * 3)
        v = self.verdicts(lambda d: d["constructors"][0].update(field_reps=[3]))
        self.assertEqual(v["tables"], "uncovered")
        v = self.verdicts(lambda d: d["bindings"][0]["binds"][0]["rhs"].update(args=42))
        self.assertEqual((v["tables"], v["metadata"]), ("uncovered", "uncovered"))

    def test_negative_refusals(self) -> None:
        v = self.verdicts(lambda d: d.update(version="2.4-draft"))
        self.assertEqual((v["header"], v["tables"]), ("fail", "uncovered"))

        def top_free(d):
            rhs = d["bindings"][0]["binds"][0]["rhs"]
            rhs.clear()
            rhs.update(kind="closure", args=[],
                       free=[{"entity": "binding", "name": "x", "ns": "v", "ord": 0}],
                       body={"e": "lit", "lit": {"l": "number", "type": "int", "value": "0"}},
                       ccs="dont-care", update="reentrant")
        self.assertEqual(self.verdicts(top_free)["free"], "fail")
        v = self.verdicts(lambda d: d["constructors"].append(copy.deepcopy(d["constructors"][0])))
        self.assertEqual(v["tables"], "fail")
        for k in ("frame-trailing", "frame-truncated", "frame-empty"):
            self.assertEqual(v[k], "Left", k)


if __name__ == "__main__":
    unittest.main()
