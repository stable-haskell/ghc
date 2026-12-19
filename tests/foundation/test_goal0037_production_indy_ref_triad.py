#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Single-reference apply via ``invokedynamic`` (ADR 0012 §1a).

Regression: the production trial maps only the single
reference-lane shape (``apply1R``: exactly one ``HoR`` argument,
no word lane and no trailing void) onto a genuine
``ApplyBootstrap.bootstrapRef`` / ``applyRef`` invokedynamic site,
and only when the generic slot-target caller sets its flag.
That caller is not unknown-only: it is the ``Right loc`` leg
for any non-``LFun`` lexical location (``LRParam``/``LRJava``
slots -- formals and let/case/grab-bound locals, including
recorded known binds at or under arity or with proved
oversaturation), while ``LFun`` callees take the direct legs
and the CAF-cell / underapplied-PAP callers pass no flag.
Every other shape stays static even under the flag: ``[HoR,HoV]``
rides ``applyRefVoid``, two-lane shapes ride ``apply2**``, and
wider shapes push surplus ``ApplyFrame``s under the static
head apply.  The generator is a ``NOINLINE`` polymorphic
``g x`` body driven through a fold over ``(function, argument)``
pairs, so -O1 cannot specialise it into a known direct call
(the real ``b0$direct`` shape in the pre-trial disassembly:
``invokestatic Apply.apply1R`` over two ``Object`` lanes).  The
same site must serve two different targets, a partially
applied (PAP) target, and an undersaturating application whose
result is still a function.  The existing settled-immutable
condy (``Dynamic`` ``code``) sites must coexist in the same
class with distinct bootstrap ordinals.

Thunk-valued callees: the thunk-captured fixture below drives
unevaluated ``thunkCap k`` application thunks with fresh
captures (101/202, alternating) through the same single site,
plus a combined PAP undersaturated through the site and then
saturated by the outer apply.  Blackhole, RTS-oversaturated
PAP, proxy PAP and pending-poll-at-site targets remain covered
only by the hand-written Java ``ApplyRef*ParityCheck`` suites
driving ``bootstrapRef`` directly; no generated-site claim is
made for those shapes (a well-typed generated source cannot
build an oversaturated PAP or arm a poll deterministically at
the site).

Positive (+): through the same site, a throwing target and a
strict target forcing a throwing argument are caught with the
exact tags, while a lazy target returns its constant without
forcing the argument thunk.

Negative (-): word-lane and two-reference slot applications
and a known direct call stay off ``bootstrapRef``/``applyRef``
with exact outputs; an unknown variable in the site body refuses
the compile with no jar, and a truncated class is rejected by
the genuine ``Loader.check``.

Every jar runs on both pinned JVMs under ``-Xverify:all``
through the normal installed launch (which itself drives
``Loader.check``), and stdout is byte-identical to the native
oracle binary compiled from the identical source.
"""
from __future__ import annotations

import os
import re
import subprocess
import sys
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
REF_DESC = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
BOOT_DESC = ("(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
             "Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;")

SITE_PRELUDE = """{-# NOINLINE indyRefSite #-}
indyRefSite :: forall a r. (a -> r) -> a -> r
indyRefSite g x = g x
{-# NOINLINE incT #-}
incT :: Int -> Int
incT y = y + 100
{-# NOINLINE dblT #-}
dblT :: Int -> Int
dblT y = y * 3 + 1
{-# NOINLINE add2 #-}
add2 :: Int -> Int -> Int
add2 y z = y * 10 + z
"""

REGRESSION = "module Main where\n" + SITE_PRELUDE + """{-# NOINLINE partialSite #-}
partialSite :: forall a b r. (a -> b -> r) -> a -> b -> r
partialSite g x = g x
targets :: [(Int -> Int, Int)]
targets = [(incT, 37), (dblT, 37), (add2 7, 5)]
main :: IO ()
main = do
  print (foldl (\\acc (g, x) -> acc + indyRefSite g x) 0 targets)
  print (partialSite add2 7 5)
"""
# Independent oracle: (37+100) + (37*3+1) + (7*10+5) = 324; 7*10+5 = 75.
REGRESSION_OUT = b"324\n75\n"

POSITIVE = """{-# LANGUAGE BangPatterns #-}
module Main where
import Control.Exception (SomeException, evaluate, try)
""" + SITE_PRELUDE + """{-# NOINLINE throwT #-}
throwT :: Int -> Int
throwT y = if y == 0 then error "indy-ref-throw42" else y + 5
{-# NOINLINE strictT #-}
strictT :: Int -> Int
strictT !y = y + 1
{-# NOINLINE constT #-}
constT :: Int -> Int
constT _ = 42
main :: IO ()
main = do
  r1 <- try (evaluate (indyRefSite throwT 0)) :: IO (Either SomeException Int)
  case r1 of
    Left _ -> putStrLn "caught-throw42"
    Right v -> print v
  r2 <- try (evaluate (indyRefSite strictT (error "indy-ref-arg42")))
          :: IO (Either SomeException Int)
  case r2 of
    Left _ -> putStrLn "caught-arg42"
    Right v -> print v
  print (indyRefSite constT (error "must-stay-lazy-42"))
"""
POSITIVE_OUT = b"caught-throw42\ncaught-arg42\n42\n"

THUNK_CAPTURED = "module Main where\n" + SITE_PRELUDE + """{-# NOINLINE mkCap #-}
mkCap :: Int -> Int -> Int
mkCap k y = y + k
{-# NOINLINE thunkCap #-}
thunkCap :: Int -> (Int -> Int)
thunkCap k = mkCap k
thunkTargets :: [(Int -> Int, Int)]
thunkTargets =
  [ (thunkCap 101, 101), (thunkCap 202, 202)
  , (thunkCap 101, 101), (thunkCap 202, 202) ]
main :: IO ()
main = do
  print (foldl (\\acc (g, x) -> acc + indyRefSite g x) 0 thunkTargets)
  print ((indyRefSite mkCap 100) 37)
"""
# Independent oracle: each pair field ``thunkCap k`` is an unevaluated
# application thunk until the site demands it; it then forces to the
# ``mkCap k`` PAP capturing that call's own k, so the fold sums
# 101+101 + 202+202 + 101+101 + 202+202 = 1212 (a PIC caching the first
# capture instead of installing each PAP's own capture would diverge).
# The second line undersaturates ``mkCap`` through the same site
# (combined PAP capturing 100) and saturates it with the outer apply.
THUNK_CAPTURED_OUT = b"1212\n137\n"

INELIGIBLE = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts (Int#, (+#), Int(I#))
{-# NOINLINE incW #-}
incW :: Int# -> Int#
incW y = y +# 7#
{-# NOINLINE wordSite #-}
wordSite :: (Int# -> Int#) -> Int# -> Int#
wordSite g x = g x
{-# NOINLINE runW #-}
runW :: Int# -> Int#
runW x = wordSite incW x
{-# NOINLINE add2 #-}
add2 :: Int -> Int -> Int
add2 y z = y * 10 + z
{-# NOINLINE rrSite #-}
rrSite :: forall a b r. (a -> b -> r) -> a -> b -> r
rrSite g x y = g x y
main :: IO ()
main = do
  print (I# (runW 41#))
  print (rrSite add2 7 5)
  print (add2 1 2)
"""
INELIGIBLE_OUT = b"48\n75\n12\n"

BAD_UNKNOWN = REGRESSION.replace("indyRefSite g x = g x",
                                 "indyRefSite g x = missingFn42 x", 1)

PROBE = """
import ghcjvm.rts.*; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      if (zf.getEntry(a[1] + ".class") == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(zf.getEntry(a[1] + ".class")).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    } } }
"""

CP_UTF8 = re.compile(r"^\s*#(\d+) = Utf8\s+(.*)$")
CP_CLASS = re.compile(r"^\s*#(\d+) = Class\s+#(\d+)")
CP_STATIC_HANDLE = re.compile(r"^\s*#(\d+) = MethodHandle\s+6:#(\d+)")
CP_REF = re.compile(r"^\s*#(\d+) = (?:Methodref|InterfaceMethodref)"
                    r"\s+#(\d+)\.#(\d+)")
CP_NT = re.compile(r"^\s*#(\d+) = NameAndType\s+#(\d+):#(\d+)")
CP_INDY = re.compile(r"^\s*#(\d+) = InvokeDynamic\s+#(\d+):#(\d+)")
CP_DYN = re.compile(r"^\s*#(\d+) = Dynamic\s+#(\d+):#(\d+)")
BS_ENTRY = re.compile(r"^\s*(\d+):\s+#(\d+)\s+REF_invokeStatic\s+(\S+)")
# Switch targets also use "number: number". Only instructions
# have a mnemonic after the colon.
INSN = re.compile(r"^\s*(\d+):\s+([a-z][a-z0-9_]*)\b")
INDY_COMMENT = re.compile(
    r"InvokeDynamic\s+#(\d+):applyRef:\(Lghcjvm/rts/Fiber;"
    r"Ljava/lang/Object;Ljava/lang/Object;\)I")


def parse_bootstraps(lines):
    """Resolve every BootstrapMethods ordinal to (owner, name:desc, nt)."""
    utf8, refs, raw_nts, raw_boots = {}, {}, {}, {}
    classes, handles = {}, {}
    for ln in lines:
        if m := CP_UTF8.match(ln):
            utf8[int(m.group(1))] = m.group(2)
        elif m := CP_CLASS.match(ln):
            classes[int(m.group(1))] = int(m.group(2))
        elif m := CP_STATIC_HANDLE.match(ln):
            handles[int(m.group(1))] = int(m.group(2))
        elif m := CP_REF.match(ln):
            refs[int(m.group(1))] = (int(m.group(2)), int(m.group(3)))
        elif m := CP_NT.match(ln):
            raw_nts[int(m.group(1))] = (int(m.group(2)), int(m.group(3)))
    nts = {k: (utf8.get(a, ""), utf8.get(b, "")) for k, (a, b) in raw_nts.items()}
    in_boot = False
    for ln in lines:
        if ln.strip() == "BootstrapMethods:":
            in_boot = True
        elif in_boot and (m := BS_ENTRY.match(ln)):
            raw_boots[int(m.group(1))] = (int(m.group(2)), m.group(3))
    boots = {}
    for ordinal, (handle, name_desc) in raw_boots.items():
        # BootstrapMethods -> MethodHandle -> Methodref -> Class,
        # NameAndType. Check javap's annotation against those indices.
        cls_idx, nt_idx = refs[handles[handle]]
        owner = utf8[classes[cls_idx]]
        name, descriptor = nts[nt_idx]
        if name_desc != f"{owner}.{name}:{descriptor}":
            raise ValueError(f"inconsistent bootstrap {ordinal}: {name_desc}")
        boots[ordinal] = (owner, name_desc, (name, descriptor))
    return utf8, nts, boots


def segments(lines):
    segs, cur = [], []
    for ln in lines:
        if ln.strip() == "Code:":
            if cur:
                segs.append(cur)
            cur = [ln]
        elif ln == "}":
            break
        elif cur:
            cur.append(ln)
    if cur:
        segs.append(cur)
    return segs


class ProductionIndyRefTriadTest(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.temurin, cls.graal = temurin.parent, graal.parent
        cls.probe_dir = cls.cwd / "probe"
        cls.probe_dir.mkdir()
        (cls.probe_dir / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        rts_classes = str(cls.libexec / "rts-classes")
        res = subprocess.run(
            [str(cls.temurin / "javac"), "-cp", rts_classes, "LoaderProbe.java"],
            cwd=cls.probe_dir, timeout=120, capture_output=True)
        if res.returncode != 0:
            raise AssertionError(res.stderr[-2000:])

    def _compile(self, name, src, ok=True):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", f"-i{land}", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land, ok=ok)
        return land

    def _run_with(self, java_bin, jar):
        cmd = [str(java_bin / "java"), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar)]
        return self.run_program(cmd)

    def _native_out(self, land):
        env = dict(os.environ, HOME=str(land))
        res = subprocess.run([str(self.native_ghc), "-O1", "Main.hs", "-o", "prog"],
                             cwd=land, timeout=300, capture_output=True, env=env)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        out = self.run_program([str(land / "prog")])
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return out.stdout

    def _check_both_jvms_and_native(self, land, expected):
        jar = land / "app.jar"
        native = self._native_out(land)
        self.assertEqual(native, expected, "native oracle stdout")
        for tag, java_bin in (("temurin", self.temurin), ("graal", self.graal)):
            r = self._run_with(java_bin, jar)
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, expected, b""), tag)
        return jar

    def _javap_v(self, jar, land, tag):
        entry = "hs/main/Main.class"
        clsdir = land / ("cls-" + tag)
        dest = clsdir / entry
        dest.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            dest.write_bytes(z.read(entry))
        res = self.run_program([
            str(self.temurin / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-v", "-c", "-p", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return res.stdout.decode("utf-8", "replace").splitlines()

    def _indy_ref_sites(self, lines):
        """Numeric javap proof of applyRef/bootstrapRef sites + condy."""
        _, nts, boots = parse_bootstraps(lines)
        cp_bsm, cp_nt = {}, {}
        for ln in lines:
            if m := CP_INDY.match(ln):
                cp_bsm[int(m.group(1))] = int(m.group(2))
                cp_nt[int(m.group(1))] = int(m.group(3))
        found = []
        for seg in segments(lines):
            offsets = [int(m.group(1)) for ln in seg
                       if (m := INSN.match(ln)) and not m.group(2).startswith("#")]
            self.assertEqual(offsets, sorted(offsets))
            self.assertEqual(len(offsets), len(set(offsets)))
            for i, ln in enumerate(seg):
                if "invokedynamic" not in ln:
                    continue
                off_m = INSN.match(ln)
                cp_m = re.search(r"invokedynamic\s+#(\d+)", ln)
                self.assertIsNotNone(off_m, ln)
                self.assertIsNotNone(cp_m, ln)
                offset, cp_idx = int(off_m.group(1)), int(cp_m.group(1))
                # invokedynamic is 5 bytes: next offset exceeds by >= 5.
                if i + 1 < len(seg) and (nxt := INSN.match(seg[i + 1])):
                    self.assertGreaterEqual(int(nxt.group(1)) - offset, 5)
                bsm_ord = cp_bsm.get(cp_idx)
                self.assertIsNotNone(bsm_ord, f"unresolved CP #{cp_idx}: {ln}")
                owner, name_desc, nt = boots[bsm_ord]
                if owner == "ghcjvm/rts/ApplyBootstrap":
                    self.assertEqual(nt, ("bootstrapRef", BOOT_DESC))
                    self.assertEqual(nts[cp_nt[cp_idx]], ("applyRef", REF_DESC))
                found.append((offset, cp_idx, bsm_ord, owner, name_desc))
        ref_sites = [s for s in found
                     if s[3] == "ghcjvm/rts/ApplyBootstrap"
                     and s[4].startswith(
                         "ghcjvm/rts/ApplyBootstrap.bootstrapRef:")]
        dyn_bsms = set()
        for ln in lines:
            if m := CP_DYN.match(ln):
                dyn_bsms.add(int(m.group(2)))
        condy = [o for o in dyn_bsms
                 if boots.get(o, ("", "", ("", "")))[0]
                 == "ghcjvm/rts/LinkerCondyBootstrap"]
        return found, ref_sites, condy, boots

    def test_regression_unknown_single_ref_maps_to_bootstrapref(self):
        self.assertNotEqual(BAD_UNKNOWN, REGRESSION)
        land = self._compile("indy-ref-regression", REGRESSION)
        jar = self._check_both_jvms_and_native(land, REGRESSION_OUT)
        lines = self._javap_v(jar, land, "regression")
        text = "\n".join(lines)
        self.assertTrue(INDY_COMMENT.search(text),
                        "no applyRef invokedynamic comment in javap")
        found, ref_sites, condy, boots = self._indy_ref_sites(lines)
        self.assertGreaterEqual(len(ref_sites), 1, f"sites={found} boots={boots}")
        for offset, cp_idx, bsm_ord, owner, name_desc in ref_sites:
            self.assertIsInstance(offset, int)
            self.assertGreater(cp_idx, 0)
            self.assertEqual(owner, "ghcjvm/rts/ApplyBootstrap")
            self.assertTrue(name_desc.startswith(
                "ghcjvm/rts/ApplyBootstrap.bootstrapRef:"), name_desc)
            self.assertIn(BOOT_DESC, name_desc)
        # Segments carrying a bootstrapRef site must not also invoke
        # the old invokestatic apply1R (trial maps that shape only).
        for seg in segments(lines):
            seg_text = "\n".join(seg)
            if "ApplyBootstrap.bootstrapRef" in seg_text or \
                    INDY_COMMENT.search(seg_text):
                self.assertNotIn("Apply.apply1R", seg_text, seg[0])
        # A changed annotation alone must not manufacture a bootstrap.
        bogus = [ln.replace("REF_invokeStatic ghcjvm/rts/ApplyBootstrap.bootstrapRef:",
                            "REF_invokeStatic ghcjvm/rts/ApplyBootstrap.other:")
                 for ln in lines]
        with self.assertRaises(ValueError):
            parse_bootstraps(bogus)
        # Existing import condy coexists, on a distinct bootstrap ordinal.
        self.assertGreaterEqual(len(condy), 1, f"boots={boots}")
        self.assertTrue({s[2] for s in ref_sites}.isdisjoint(condy))
        self.assertIn("Dynamic", text)
        # Genuine Loader.check through the normal installed launch is
        # already exercised above; also drive the probe directly.
        rts_classes = str(self.libexec / "rts-classes")
        res = self.run_program([
            str(self.temurin / "java"), "-cp",
            f"{rts_classes}:{self.probe_dir}", "LoaderProbe",
            str(jar), "hs/main/Main"])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:1000])
        self.assertIn(b"LOADER-OK hs/main/Main", res.stdout)

    def test_positive_evaluation_throw_and_lazy_arg_through_site(self):
        land = self._compile("indy-ref-positive", POSITIVE)
        jar = self._check_both_jvms_and_native(land, POSITIVE_OUT)
        lines = self._javap_v(jar, land, "positive")
        _, ref_sites, _, _ = self._indy_ref_sites(lines)
        self.assertGreaterEqual(len(ref_sites), 1)

    def test_thunk_valued_callee_changing_captures_at_one_site(self):
        land = self._compile("indy-ref-thunk-captured", THUNK_CAPTURED)
        jar = self._check_both_jvms_and_native(land, THUNK_CAPTURED_OUT)
        lines = self._javap_v(jar, land, "thunk-captured")
        text = "\n".join(lines)
        self.assertTrue(INDY_COMMENT.search(text),
                        "no applyRef invokedynamic comment in javap")
        found, ref_sites, condy, boots = self._indy_ref_sites(lines)
        self.assertGreaterEqual(len(ref_sites), 1, f"sites={found} boots={boots}")
        for offset, cp_idx, bsm_ord, owner, name_desc in ref_sites:
            self.assertIsInstance(offset, int)
            self.assertGreater(cp_idx, 0)
            self.assertEqual(owner, "ghcjvm/rts/ApplyBootstrap")
            self.assertTrue(name_desc.startswith(
                "ghcjvm/rts/ApplyBootstrap.bootstrapRef:"), name_desc)
            self.assertIn(BOOT_DESC, name_desc)
        # Segments carrying a bootstrapRef site must not also invoke
        # the old invokestatic apply1R (trial maps that shape only).
        for seg in segments(lines):
            seg_text = "\n".join(seg)
            if "ApplyBootstrap.bootstrapRef" in seg_text or \
                    INDY_COMMENT.search(seg_text):
                self.assertNotIn("Apply.apply1R", seg_text, seg[0])
        # A changed annotation alone must not manufacture a bootstrap.
        bogus = [ln.replace("REF_invokeStatic ghcjvm/rts/ApplyBootstrap.bootstrapRef:",
                            "REF_invokeStatic ghcjvm/rts/ApplyBootstrap.other:")
                 for ln in lines]
        with self.assertRaises(ValueError):
            parse_bootstraps(bogus)
        # Existing import condy coexists, on a distinct bootstrap ordinal.
        self.assertGreaterEqual(len(condy), 1, f"boots={boots}")
        self.assertTrue({s[2] for s in ref_sites}.isdisjoint(condy))
        self.assertIn("Dynamic", text)
        rts_classes = str(self.libexec / "rts-classes")
        res = self.run_program([
            str(self.temurin / "java"), "-cp",
            f"{rts_classes}:{self.probe_dir}", "LoaderProbe",
            str(jar), "hs/main/Main"])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:1000])
        self.assertIn(b"LOADER-OK hs/main/Main", res.stdout)

    def test_negative_ineligible_shapes_and_bad_sources_refuse(self):
        land = self._compile("indy-ref-ineligible", INELIGIBLE)
        jar = self._check_both_jvms_and_native(land, INELIGIBLE_OUT)
        lines = self._javap_v(jar, land, "ineligible")
        _, nts, boots = parse_bootstraps(lines)
        for ln in lines:
            if m := CP_INDY.match(ln):
                nt = nts.get(int(m.group(3)), ("", ""))
                self.assertNotEqual(nt[0], "applyRef", ln)
        for owner, name_desc, _ in boots.values():
            self.assertFalse(
                owner == "ghcjvm/rts/ApplyBootstrap"
                and name_desc.startswith(
                    "ghcjvm/rts/ApplyBootstrap.bootstrapRef:"), boots)
        self.assertNotIn("bootstrapRef", "\n".join(lines))
        # Unknown variable in the site body: refuse, no jar.
        bad_land = self._compile("indy-ref-bad", BAD_UNKNOWN, ok=False)
        self.assertEqual(list(bad_land.rglob("*.jar")), [])
        # Truncated emitted class: genuine Loader.check rejects.
        trunc = land / "trunc.jar"
        with zipfile.ZipFile(trunc, "w") as z, zipfile.ZipFile(jar) as src:
            z.writestr("hs/main/Main.class",
                       src.read("hs/main/Main.class")[:-3])
        rts_classes = str(self.libexec / "rts-classes")
        res = self.run_program([
            str(self.temurin / "java"), "-cp",
            f"{rts_classes}:{self.probe_dir}", "LoaderProbe",
            str(trunc), "hs/main/Main"])
        self.assertNotEqual(res.returncode, 0, res.stdout)
        self.assertIn(b"LOADER-REJECT", res.stdout)


if __name__ == "__main__":
    unittest.main()
