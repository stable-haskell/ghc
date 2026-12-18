#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Bare ``-c`` stage-persistence levels triad (SI26/SI29/LiftErrMsg).

Regression: the bare plain one-shot lane handed ``compileOne'`` an
env with no module graph.  With implicit stage persistence off
(``ExplicitLevelImports`` / ``NoImplicitStagePersistence``) the
pinned solver answers instance-level queries from
``hsc_mod_graph``, so every visibility set collapsed to
``levels {}``: SI29 lost its ``{0, 1}``, SI26 gained spurious
``Quote``/``Lift`` refusals, and LiftErrMsg gained spurious errors
beside the real ones.  The one-shot root now installs the real
graph exactly as stock ``runHscPhase`` does (``downsweepThunk``
then ``setModuleGraph`` under the lane's isolated env), so
level-sensitive roots keep the one-shot lane, its session-flag
diagnostics and its restricted finder paths -- no demotion to
the guarded graph load, and no sibling source is ever sourced
for a ``.hi-boot`` import.

Behavioural installed tests (coordinator-run) compile genuine
fixtures through the installed ``ghc``.
"""
from __future__ import annotations

import hashlib
import os
import subprocess
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

# Verbatim upstream SI29 (pinned 9.14 testsuite, splice-imports).
SI29_SRC = """{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ExplicitLevelImports #-}
{-# LANGUAGE NoImplicitPrelude #-}
module SI29 where

import quote Prelude -- Introduces Prelude at level 1
import Prelude

-- Interesting case: An instance for a wired-in type, that should always be available
-- since we don't require level checking for the wired-in type itself.
main = $([| id |])
"""

# Verbatim upstream SI26 (pinned 9.14 testsuite, splice-imports):
# level-qualified imports of package modules only; must compile.
SI26_SRC = """{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE ExplicitLevelImports #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module SI26 where

-- Test using 'quote' as a post-qualifier in imports
import Prelude quote
import Prelude quote qualified as P
import quote Prelude qualified as P2

-- Test using 'splice' as a post-qualifier in imports
import Language.Haskell.TH.Syntax splice

import splice Language.Haskell.TH.Syntax qualified as TH
import Language.Haskell.TH.Syntax splice qualified as TH2

-- Use the imported modules
testQuote = [| id |]
testQuote2 = [| P.id |]
testQuote3 = [| P2.id |]

testSplice = $(lift "Hello from splice")
testSplice2 = $(TH.lift "Hello from splice2")
testSplice3 = $(TH2.lift "Hello from splice3")
"""

# Verbatim upstream T14887 (pinned 9.14 testsuite, indexed-types):
# stock bare -c reports with session flags, so the file pragma
# -fprint-explicit-kinds must not colour the diagnostic.
T14887_SRC = """{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -fprint-explicit-kinds #-}
module T14887 where

import Data.Kind
import Data.Type.Equality

type family Foo1 (e :: (a :: k) :~: (a :: k)) :: Type where
  Foo1 (e :: a :~: a) = a :~: a

type family Foo2 (k :: Type) (e :: (a :: k) :~: (a :: k)) :: Type where
  Foo2 k (e :: a :~: a) = a :~: a
"""

# Signature only: a binding in an .hs-boot file is illegal
# ([GHC-58195] Illegal binding in an hs-boot file, import90
# control), exactly as boot68's signature-only boot fixtures.
BOOT_SRC = """module Boot where

bootVal :: Int
"""

POISON_BOOT_SRC = """module Boot where

bootVal :: Int
bootVal = poisonSiblingName98765
"""

SIBLING_MAIN_SRC = """module SibMain where

import {-# SOURCE #-} Boot

bad :: String
bad = bootVal
"""

# Verbatim upstream LiftErrMsg (pinned 9.14 testsuite, quotes).
LIFTERR_SRC = """{-# LANGUAGE NoImplicitStagePersistence #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
module LiftErrMsg where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax

data B = B

local_b :: [B]
local_b = [B]

test :: Q Exp
test = [| id |]

test2 :: Q Exp
test2 = [| (id, id) |]

test3 :: Q Exp
test3 = [| local_b |]

test4 :: a -> Q Exp
test4 x = [| x |]

test5 :: Lift a => a -> Q Exp
test5 x = [| x |]
"""

# Level-correct quote: Prelude imported at level 1, used in a quote.
# NoMonomorphismRestriction like upstream SI26: without it the
# unannotated quote generalises to an ambiguous Quote m0
# ([GHC-39999], import90 control); a Q Exp annotation is not in
# scope here (TH.Syntax is never imported).
POS_SRC = """{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ExplicitLevelImports #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
module PosLevels where

import quote Prelude
import Prelude

testQuote = [| id |]
"""

# Locally defined Lift instance used in a top-level splice: the
# evidence is bound at level 0 and must be refused at level -1.
NEG_SRC = """{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoImplicitStagePersistence #-}
module NegLevels where

import Language.Haskell.TH.Syntax

data T = T

instance Lift T where
  lift _ = [| T |]

main = $(lift T)
"""


class ImportLevelsInstalled(InstalledCompilerFixture):
    """Real installed bare -c level behaviour."""

    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        # Use Pixel's extended boot archive. Template Haskell quotes
        # reference GHC.Internal.TH.Syntax at code generation time.
        cls.boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not cls.boot.is_file():
            raise unittest.SkipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to Pixel's combined boot JAR")
        with cls.ghc.open("rb") as exe, cls.boot.open("rb") as boot:
            cls.compiler_sha = hashlib.file_digest(exe, "sha256").hexdigest()
            cls.boot_sha = hashlib.file_digest(boot, "sha256").hexdigest()

    def run_ghc(self, land, args):
        # The verified private cache selects the boot-sibling path. A
        # cold command without it would chase the implementation.
        # The cache root and source directory must be disjoint.
        cache = adapter.bmstg_cache_env(
            self.compiler_sha, self.boot_sha, self.libexec / "rts-classes",
            args, root=self.cwd / "cache")
        if any(arg.endswith((".hs", ".lhs")) for arg in args):
            self.assertEqual(cache.get("GHCJVM_TESTSUITE_BMSTG_ENABLE"), "1")
        return subprocess.run([self.ghc, *args], cwd=land, env=self.child | cache,
                              capture_output=True, timeout=240)

    def bare_args(self, args):
        got = argv_mod.production_argv(list(args), self.boot)
        self.assertNotIn("--make", got)
        return got

    def assert_no_jar(self, land):
        self.assertEqual(list(land.rglob("*.jar")), [])

    # Regression: SI29 must report the real visibility set, and
    # LiftErrMsg must not gain spurious empty-level errors.
    def test_regression_levels_are_not_empty(self):
        land = self.workdir("levelsregr")
        (land / "SI29.hs").write_text(SI29_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "SI29.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"is bound at levels {0, 1} but used at level -1",
                      r.stderr)
        self.assertNotIn(b"levels {}", r.stderr)
        self.assert_no_jar(land)

        # SI26 verbatim: level-qualified package imports at quote
        # and splice level must compile (pre-fix: spurious
        # Quote/Lift refusals from the empty graph).
        land26 = self.workdir("levelsregr26")
        (land26 / "SI26.hs").write_text(SI26_SRC)
        r = self.run_ghc(land26, self.bare_args(["-c", "SI26.hs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertNotIn(b"levels {}", r.stderr)
        self.assertTrue(list(land26.rglob("*.jar")),
                        "SI26 published no jar")

        (land / "LiftErrMsg.hs").write_text(LIFTERR_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "LiftErrMsg.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        # Verbatim upstream quotes/LiftErrMsg.stderr wording:
        # "Level error: ‘id’ is bound at level 0 but used at
        # level 1" (and likewise local_b and x for test3/test4;
        # test5's Lift constraint is the accepted shape).
        self.assertIn("Level error: \u2018id\u2019 is bound at level 0 "
                      "but used at level 1".encode(), r.stderr)
        self.assertIn("Level error: \u2018local_b\u2019 is bound at level 0 "
                      "but used at level 1".encode(), r.stderr)
        self.assertIn("Level error: \u2018x\u2019 is bound at level 0 "
                      "but used at level 1".encode(), r.stderr)
        self.assertNotIn(b"levels {}", r.stderr)
        self.assert_no_jar(land)

    # The installed graph keeps stock one-shot diagnostics: a
    # level-sensitive-shape root still reports with session flags,
    # so a file -fprint-explicit-kinds pragma cannot colour it
    # (T14887 verbatim; the inferred kind renders without explicit
    # kinds exactly as upstream).
    def test_oneshot_diagnostics_retained(self):
        land = self.workdir("levelsoneshot")
        (land / "T14887.hs").write_text(T14887_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "T14887.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"The kind of \xe2\x80\x98Foo2\xe2\x80\x99 is ill-scoped",
                      r.stderr)
        self.assertIn(b"Inferred kind: Foo2 :: forall (a :: k). "
                      b"forall k -> (a :~: a) -> *", r.stderr)
        self.assert_no_jar(land)

    # The downsweep under the isolated env must not source the
    # sibling implementation for a .hi-boot import: with a poison
    # Boot.hs beside the published Boot.hi-boot, SibMain's own
    # type error is reported and the poison name never appears.
    def test_no_sibling_sourcing(self):
        land = self.workdir("levelssibling")
        (land / "Boot.hs-boot").write_text(BOOT_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "Boot.hs-boot"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertTrue((land / "Boot.hi-boot").exists(),
                        "no Boot.hi-boot published")
        (land / "Boot.hs").write_text(POISON_BOOT_SRC)
        (land / "SibMain.hs").write_text(SIBLING_MAIN_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "SibMain.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"bootVal", r.stderr)
        self.assertNotIn(b"poisonSiblingName98765", r.stderr)
        self.assertNotIn(b"Boot.hs:", r.stderr)

    # Positive: a level-correct explicit-level quote compiles and
    # publishes; a plain implicit-persistence quote still compiles
    # on the retained one-shot lane.
    def test_positive_level_correct_compiles(self):
        land = self.workdir("levelspos")
        (land / "PosLevels.hs").write_text(POS_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "PosLevels.hs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        jars = list(land.rglob("*.jar"))
        self.assertTrue(jars, "no jar published")
        with zipfile.ZipFile(jars[0]) as z:
            self.assertTrue(any(n.endswith("PosLevels.class")
                                for n in z.namelist()), z.namelist()[:20])

        (land / "PosPlain.hs").write_text(
            "{-# LANGUAGE TemplateHaskellQuotes #-}\n"
            "module PosPlain where\n"
            "import Language.Haskell.TH.Syntax\n"
            "test :: Q Exp\ntest = [| id |]\n")
        r = self.run_ghc(land, self.bare_args(["-c", "PosPlain.hs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])

    # Negative: a genuinely badly-levelled local instance is still
    # refused (no silent miscompilation, no empty-levels text), and
    # a level-sensitive root with a missing import fails closed.
    def test_negative_bad_level_and_missing_fail_closed(self):
        land = self.workdir("levelsneg")
        (land / "NegLevels.hs").write_text(NEG_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "NegLevels.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertNotIn(b"panic", r.stderr.lower())
        self.assertNotIn(b"levels {}", r.stderr)
        self.assert_no_jar(land)

        (land / "MissingLevels.hs").write_text(
            "{-# LANGUAGE ExplicitLevelImports #-}\n"
            "module MissingLevels where\n"
            "import quote NoSuchModuleLevels\n"
            "x :: Int\nx = 1\n")
        r = self.run_ghc(land, self.bare_args(["-c", "MissingLevels.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"Could not find module", r.stderr)
        self.assert_no_jar(land)


if __name__ == "__main__":
    unittest.main()
