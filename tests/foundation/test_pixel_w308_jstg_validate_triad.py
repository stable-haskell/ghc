#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w308 JSTG validator bounds (Wave 308 slot 03).

Regression: ExprValidate.validateLit and CaseValidate alt-lit accepted
out-of-range numbers (int8 128, word8 -1, char 1114112), duplicate JSON
object keys passed both slices, and LiteralValidate passed malformed
float bits; all are now refused. CheckNat gained a 10-numeral length
guard (verdict unchanged). Binder/Scope controls are pinned unchanged.
Positive: exact width boundaries pass. Negative: adjacent out-of-range
values, duplicate keys, bad hex/bits, huge ord text fail closed.
"""
from __future__ import annotations
import json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities",
          "-Wredundant-constraints", "-Wmissing-export-lists"]
PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BinderValidate (validateBinders)
import CaseValidate (validateAltCon)
import ExprValidate (validateIdentity, validateLit)
import Jstg.Json (JVal, parseJson)
import LiteralValidate (validateLiterals)
import ScopeValidate (validateScope)
import Validate (Verdict (..))
import System.Environment (getArgs)
cls :: Verdict -> String
cls Pass = "pass"
cls (Fail _) = "fail"
cls (Uncovered _) = "uncovered"
apply :: String -> JVal -> Verdict
apply "lit" = validateLit
apply "altcon" = validateAltCon
apply "ident" = validateIdentity
apply "litdoc" = validateLiterals
apply "scope" = validateScope
apply "bind" = validateBinders
apply sel = const (Uncovered sel)
main :: IO ()
main = do
  (sel : files) <- getArgs
  mapM_ (one sel) files
  where
    one sel path = do
      raw <- readFile path
      putStrLn (case parseJson raw of
        Left err -> "parse:" ++ err
        Right v -> cls (apply sel v))
"""
def loc(n, o=0): return dict(entity="binding", name=n, ns="v", ord=o)
def litdoc(litv):
    top = dict(entity="binding", name="f", ns="v", unit="main", module="Main")
    body = dict(e="lit", lit=litv)
    rhs = dict(kind="closure", args=[], free=[], body=body, ccs="current", update="reentrant")
    b = dict(binder=dict(exported=True, id=top, reps=["lifted"]), rhs=rhs)
    return dict(format="jstg", version="2.2-draft", module=dict(unit="main", name="Main"),
        bindings=[dict(kind="bind", rec=False, binds=[b])], constructors=[], externals=[],
        interface=dict(hash="0" * 32, imports=[]), opt="-O1", opt_flags=[],
        producer=dict(frontend="x", ghc="9.14"),
        profile=dict(jstg_abi="jstg-2.2-draft", machine_model="jvm64", profile_id="p",
                     source_profile="s", word_bits=64), requires=[], tycons=[])
def num(ty, val): return dict(l="number", type=ty, value=val)
CASE = dict(e="case", scrut=dict(e="lit", lit=num("int", "0")),
    binder=dict(id=loc("ds"), reps=["lifted"]), alt_type=dict(t="poly"),
    alts=[dict(con=dict(c="default"), binders=[],
               rhs=dict(e="app", fun=loc("ds"), args=[]))])
def scopedoc(body=None):
    d = litdoc(num("int", "0"))
    d["bindings"][0]["binds"][0]["rhs"]["body"] = body or CASE
    return d
def verdicts(ghc, tmp, cases):
    src = Path(tmp) / "Probe.hs"; src.write_text(PROBE)
    exe = Path(tmp) / "probe"
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    cmd = [str(ghc), "--make", *STRICT, "-hide-all-packages", "-package", "base",
           f"-i{JSTG}", str(src), "-outputdir", str(Path(tmp) / "out"), "-o", str(exe)]
    r = subprocess.run(cmd, capture_output=True, text=True, env=env, timeout=600)
    assert r.returncode == 0, r.stderr[-3000:]
    out = {}
    bysel = {}
    for name, sel, want, payload in cases:
        p = Path(tmp) / f"{name}.json"
        p.write_text(payload if isinstance(payload, str) else json.dumps(payload, separators=(",", ":")))
        bysel.setdefault(sel, []).append((name, want, p))
    for sel, rows in bysel.items():
        r = subprocess.run([str(exe), sel] + [str(p) for _, _, p in rows],
                           capture_output=True, text=True, env=env, timeout=120)
        assert r.returncode == 0, r.stderr[-2000:]
        for (name, want, _), got in zip(rows, r.stdout.splitlines()):
            out[name] = (want, got.strip())
    return out
class W308Triad(unittest.TestCase):
    def test_bounds_dupkeys_hex_and_scope_controls(self):
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc-9.14.1") or shutil.which("ghc")
        if not ghc or not Path(ghc).exists(): self.skipTest("no pinned ghc")
        huge_ord = '{"entity":"binding","name":"x","ns":"v","ord":' + "9" * 100 + "}"
        scrut_bad = json.loads(json.dumps(CASE)); scrut_bad["scrut"] = dict(e="app", fun=loc("ds"), args=[])
        dup_top = scopedoc(); dup_top["bindings"].append(dup_top["bindings"][0])
        cases = [
            ("r-int8-above", "lit", "fail", num("int8", "128")),
            ("r-word-neg", "lit", "fail", num("word8", "-1")),
            ("r-char-above", "lit", "fail", dict(l="char", value="1114112")),
            ("r-dupkey", "lit", "fail", '{"l":"number","l":"char","type":"int","value":"1"}'),
            ("r-altcon-range", "altcon", "fail", dict(c="lit", lit=num("int8", "128"))),
            ("r-altcon-dup", "altcon", "fail", '{"c":"lit","c":"default","lit":{"l":"null-addr"}}'),
            ("r-litdoc-badbits", "litdoc", "uncovered", litdoc(dict(l="float", bits="ZZZZZZZZ"))),
            ("p-int8-lo", "lit", "pass", num("int8", "-128")),
            ("p-int8-hi", "lit", "pass", num("int8", "127")),
            ("p-word64-max", "lit", "pass", num("word64", "18446744073709551615")),
            ("p-bignat-huge", "lit", "pass", num("bignat", "9" * 60)),
            ("p-char-max", "lit", "pass", dict(l="char", value="1114111")),
            ("p-float-ok", "lit", "pass", dict(l="float", bits="40490fdb")),
            ("p-altcon-lit", "altcon", "pass", dict(c="lit", lit=num("int8", "127"))),
            ("p-litdoc-good", "litdoc", "pass", litdoc(num("word8", "255"))),
            ("p-scope-good", "scope", "pass", scopedoc()),
            ("p-bind-good", "bind", "pass", scopedoc()),
            ("n-int16-above", "lit", "fail", num("int16", "32768")),
            ("n-int32-below", "lit", "fail", num("int32", "-2147483649")),
            ("n-word16-above", "lit", "fail", num("word16", "65536")),
            ("n-char-long", "lit", "fail", dict(l="char", value="10000000")),
            ("n-huge-ord", "ident", "fail", huge_ord),
            ("n-litdoc-badhex", "litdoc", "uncovered", litdoc(dict(l="string", bytes="abc"))),
            ("n-litdoc-shortbits", "litdoc", "uncovered", litdoc(dict(l="double", bits="00ff"))),
            ("n-scope-scrut", "scope", "fail", scopedoc(scrut_bad)),
            ("n-bind-duptop", "bind", "fail", dup_top),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            got = verdicts(Path(ghc), tmp, cases)
        for name, sel, want, _ in cases:
            self.assertEqual(got[name], (want, want), f"{name} ({sel})")
if __name__ == "__main__":
    unittest.main()
