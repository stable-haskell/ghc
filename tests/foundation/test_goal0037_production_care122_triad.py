#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 care122 triad: malformed createAdjustor lanes fail closed.

Regression: a re-entered .mstg whose createAdjustor carrier (the
enabled makeStablePtr# StablePtr# on the addr lane) is a variable
with no recorded addr formal rep and no planned SlotAddr static
was accepted via ``Nothing -> pure ()``, emitting a load lowerRArg
could not prove reference-lane safe -- unverifiable bytecode
(VerifyError at class load) instead of a compile-time refusal.
Positive (+): the real pinned wrapper shape (pure and IO
flavours, addr formal carrier + descriptor case binder, the
exact ``4c4c`` type string) compiles to a Loader-checked jar.
Negative (-): the same dumped MSTG with the carrier or the
type-string field (a ``(lit (string "4c4c"))`` literal, not a
variable) swapped for the unrecorded top-level ``target``
ident refuses fail-closed naming the lane, no jar.  Mutation
is by positional arg field of the first createAdjustor op --
[var carrier, lit-label wrapper, lit-string type-string,
var State#] -- never by ``(var ...)`` occurrence index, whose
second hit is the State# argument.
"""
from __future__ import annotations
import re, subprocess, unittest, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

HS = """{-# LANGUAGE ForeignFunctionInterface #-}
module WrapMod where
import Foreign
type F = Int -> Int
type IOF = Int -> IO Int
foreign import ccall "wrapper" wrapP :: F -> IO (FunPtr F)
foreign import ccall "wrapper" wrapIO :: IOF -> IO (FunPtr IOF)
target :: Int -> Int
target x = x + 1
useT :: IO (FunPtr F)
useT = wrapP target
"""
STATIC = '(foreign-static "ccall" "unsafe" "createAdjustor" t)'
TARGET = re.compile(r'\(ident [^()]*?"target"[^()]*?\)')

def _sexpr_end(text, start):
    assert text[start] == "(", "sexpr must start at '('"
    depth = 0; quoted = False; i = start
    while i < len(text):
        c = text[i]
        if quoted:
            if c == "\\":
                i += 2; continue
            if c == '"':
                quoted = False
        elif c == '"':
            quoted = True
        elif c == "(":
            depth += 1
        elif c == ")":
            depth -= 1
            if depth == 0:
                return i + 1
        i += 1
    raise AssertionError("unbalanced sexpr in dumped MSTG")

def _arg_spans(text):
    """Spans of the args of the FIRST createAdjustor op in `text`."""
    idx = text.index(STATIC)
    a = text.index("(args", idx)
    end = _sexpr_end(text, a)
    spans = []; i = a + len("(args")
    while True:
        while i < end and text[i] in " \n\t":
            i += 1
        if i >= end - 1:
            break
        assert text[i] == "(", f"unexpected args content: {text[i:i + 20]!r}"
        j = _sexpr_end(text, i); spans.append((i, j)); i = j
    return spans

def _kind(field):
    if field.startswith("(var "):
        return "var"
    if field.startswith("(lit (string "):
        return "lit-string"
    if field.startswith("(lit (label ") and field.endswith('"function"))'):
        return "lit-label"
    if field.startswith("(lit (null-addr"):
        return "lit-null-addr"
    if field.startswith("(lit "):
        return "lit-other"
    return "other"

def adjustor_fields(text):
    return [text[s:e] for s, e in _arg_spans(text)]

def adjustor_arg_kinds(text):
    return [_kind(f) for f in adjustor_fields(text)]

def swap_adjustor_field(text, field):
    """Replace arg `field` (0 carrier, 2 type-string) of the first
    createAdjustor op with ``(var <target ident>)``; the other
    three args, State# included, stay byte-identical.  Positional
    shape is [var, lit-label, lit-string|var, var] (upstream
    ``adj_args`` + state token; MstgCodec.encodeArg).  Indexing
    ``(var ...)`` occurrences instead would hit the State# var
    at index 1 and never reach the literal type-string."""
    assert field in (0, 2), f"only carrier/type-string lanes mutate, not {field}"
    tgt = TARGET.search(text)
    assert tgt, "target ident not in dump"
    spans = _arg_spans(text)
    kinds = [_kind(text[s:e]) for s, e in spans]
    assert len(spans) == 4, f"createAdjustor wants 4 args, saw {kinds}"
    assert kinds[0] == "var" and kinds[1] == "lit-label" and kinds[3] == "var", kinds
    assert kinds[2] in ("lit-string", "var"), kinds
    s, e = spans[field]
    return text[:s] + f"(var {tgt.group(0)})" + text[e:]

class Care122(InstalledCompilerFixture):
    def land(self, name):
        d = self.cwd / name; d.mkdir(parents=True, exist_ok=True)
        (d / "WrapMod.hs").write_text(HS, encoding="utf-8")
        return d
    def dump(self, land):
        res = subprocess.run([str(self.ghc), "--dump-mstg", "-", "--rts-abi=production",
                              "--boot-jar", self.libexec / "boot.jar", "--entry", "main", "WrapMod.hs"],
                             cwd=land, timeout=300, capture_output=True, env=self.child)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        text = res.stdout.decode()
        self.assertIn(STATIC, text)
        return text
    def swap_var(self, text, which):
        """Replace the carrier (field 0) or type-string (field 2)
        arg of the first createAdjustor op with the unrecorded
        top-level ``target`` ident (no addr formal rep, no
        SlotAddr static); every other arg stays byte-identical."""
        return swap_adjustor_field(text, which)
    def compile_mstg(self, tag, mutated):
        land = self.cwd / f"mut-{tag}"; land.mkdir(parents=True, exist_ok=True)
        (land / f"Mut{tag}.mstg").write_text(mutated, encoding="utf-8")
        res = self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                      "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                      f"Mut{tag}.mstg", "-o", "bad.jar"],
                           "bad.jar", land, ok=False)
        self.assertFalse((land / "bad.jar").exists(), "refusal must write no jar")
        return res
    def loader_ok(self, land, jar):
        rts = self.libexec / "rts-classes"
        (land / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        javac = subprocess.run([str(self.jdk / "javac"), "-cp", str(rts), "LoaderProbe.java"],
                               cwd=land, timeout=120, capture_output=True)
        self.assertEqual(javac.returncode, 0, javac.stderr[-2000:])
        res = self.run_program([str(self.jdk / "java"), "-Xmx256m", "-XX:-UsePerfData",
                                "-cp", f"{rts}:{land}:{jar}", "LoaderProbe", str(jar), "hs/main/WrapMod"])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[-2000:])
        self.assertIn(b"LOADER-OK hs/main/WrapMod", res.stdout)
    def build(self, land):
        self.compile(self.ghc, ["--target=jvm", "--rts-abi=production",
                                "--boot-archive", "--boot-jar", self.libexec / "boot.jar",
                                "WrapMod.hs", "-o", "wrap.jar"], "wrap.jar", land)
        return land / "wrap.jar"
    def test_regression_unrecorded_carrier_refused(self):
        text = self.dump(self.land("regsrc"))
        res = self.compile_mstg("carrier", self.swap_var(text, 0))
        self.assertIn(b"createAdjustor carrier", res.stderr)
        self.assertIn(b"no addr formal rep", res.stderr)
    def test_positive_real_wrapper_shape_loads(self):
        land = self.land("positive")
        jar = self.build(land)
        with zipfile.ZipFile(jar) as z:
            self.assertIn(b"createAdjustor", z.read("hs/main/WrapMod.class"))
        self.assertEqual(self.dump(land).count('(string "4c4c")'), 2)
        self.loader_ok(land, jar)
    def test_negative_unrecorded_typestring_refused(self):
        text = self.dump(self.land("negsrc"))
        res = self.compile_mstg("typestr", self.swap_var(text, 2))
        self.assertIn(b"createAdjustor type-string", res.stderr)
        self.assertIn(b"no addr formal rep", res.stderr)

if __name__ == "__main__":
    unittest.main()
