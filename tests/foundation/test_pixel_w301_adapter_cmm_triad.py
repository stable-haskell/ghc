#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W301 adapter flags/Cmm triad (adapter door only; the production
door in ``unified_testsuite_argv.py`` is another slot's file).

Diagnosis (pinned 9.14 ``all.T`` rows behind the 893009f10 pixel
``unsupported compiler flag`` / ``*.cmm`` clusters):

* ``driver:T12752pass`` (``compile ['-DSHOULD_PASS=1 -Wcpp-undef']``)
  died on glued ``-D``. Pinned ``Session.hs`` registers ``D``/``U``
  as ``AnySuffix`` CPP define/undef spellings the frontend's own
  Cpp phase applies to ``.hs`` sources, and JarMain's legacy CLI
  already forwards them (``isCppDefine``). The adapter was the
  lagging layer. Genuine admission: glued forms only, verbatim.
* Already riding at 45aa13622, pinned here against regression:
  ``package07e``/``package08e`` renaming ``-package`` + trailing
  ``-hide-package ghc``, ``T22884`` ``-hide-package text``, and
  ``driver:json_dump`` exact ``-ddump-json``.
* ``rts:T22795b/c`` (``-single-threaded`` / ``-threaded
  -single-threaded``) print ``hostIsThreaded`` -- a real execution
  model difference, REFUSE class: stays refused, never dropped.
* ``driver:T12062`` carries ``-j0``: both doors deliberately refuse
  the zero-cores spelling (``-j``/``-j<N>`` ride on ``--make`` only).
* ``bytecode:T22376`` carries inert ``-fwrite-if-simplified-core``
  (flags8 refusal stands); byte-code selectors ride ``--make`` only.
* ``-F``/``-pgmF``/``-optF`` name an external preprocessor program:
  tool/program flags with no lane here (GhcdMain refuses the same
  family). Stay refused. ``-I<dir>`` keeps its C-toolchain refusal.
* ``-ddump-cmm`` on ``.hs``: capture replaces StgToCmm, so the dump
  would be empty against its goldens. Stays refused (the riding
  ``-ddump-cmm-from-stg`` and ``-dcmm-lint`` lanes are unchanged).
* ``*.cmm`` inputs split in upstream ``all.T`` into pure ``cmm_src``
  compile checks (``cmm/should_compile``, ``codeGen`` T7574/T9329/
  T10518: ``-c -no-hs-main file.cmm``, some ``-ddump-cmm``) and
  mixed ``.hs + *_cmm.cmm`` run rows (``cmm_test`` /
  ``multi_compile_and_run``: AtomicFetch/ByteSwitch/PopCnt/...).
  Neither has a JVM target (INV-FFI-003 forbids fake Cmm lowering),
  so both keep refusing -- now naming the Cmm lane instead of the
  generic ``.hs`` link profile. ``.hsig`` positionals likewise name
  the Backpack lane. No fabricated passes.
"""
from __future__ import annotations
import importlib.util, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod; spec.loader.exec_module(mod)
    return mod

adapter = _load("adapter_w301", ROOT / "scripts/ghc_testsuite_compiler_adapter.py")
ca = adapter.compile_arguments

DEFINE_OK = ("-DSHOULD_PASS=1", "-DFOO", "-DNAME=a=b", "-DX_1=0", "-UFOO", "-U_BAR1")

class W301Test(unittest.TestCase):
    def test_regression_t12752pass_shape(self):
        got = ca(["-c", "T12752pass.hs", "-DSHOULD_PASS=1", "-Wcpp-undef"])
        self.assertIn("-DSHOULD_PASS=1", got)
        self.assertIn("-Wcpp-undef", got)

    def test_regression_already_riding_shapes(self):
        for argv in (
            ["-c", "T22884.hs", "-hide-package", "text"],
            ["-c", "package07e.hs", "-package",
             "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)",
             "-package", "ghc", "-hide-package", "ghc"],
            ["-c", "package08e.hs", "-package",
             "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)",
             "-hide-package", "ghc"],
            ["-c", "json_dump.hs", "-ddump-json"],
            ["-c", "Main.hs", "-dcmm-lint", "-ddump-cmm-from-stg"],
        ):
            with self.subTest(argv=argv):
                ca(argv)  # must not raise

    def test_positive_defines_verbatim_repeated_ordered(self):
        got = ca(["-c", "Main.hs", *DEFINE_OK, *DEFINE_OK])
        self.assertEqual([t for t in got if t.startswith(("-D", "-U"))],
                         list(DEFINE_OK) * 2)
        got = ca(["-o", "p", "Main.hs", "-DSHOULD_PASS=1"])
        self.assertIn("-DSHOULD_PASS=1", got)

    def test_negative_malformed_defines_refuse(self):
        for tok in ("-D", "-U", "-D1ABC", "-D=1", "-DFOO=", "-U1X",
                    "-D FOO", "-DFOO BAR", "-Dfoo-bar", "-D FOO=1"):
            with self.subTest(tok=tok):
                with self.assertRaises(adapter.AdapterError):
                    ca(["-c", "Main.hs", tok])
        # Space form: AnySuffix never consumes the next token.
        with self.assertRaises(adapter.AdapterError):
            ca(["-c", "Main.hs", "-D", "SHOULD_PASS=1"])

    def test_negative_refused_flag_families(self):
        # Execution-model / tool-program / inert / Cmm-dump spellings
        # and lane-gated spellings off their lane stay refused.
        for argv in (
            ["-o", "p", "T22795b.hs", "-single-threaded"],
            ["-o", "p", "T22795c.hs", "-threaded", "-single-threaded"],
            ["--make", "T12062", "-v0", "-j0"],
            ["-c", "T22376.hs", "-fwrite-if-simplified-core"],
            ["-c", "T22376.hs", "-fbyte-code-and-object-code"],
            ["-c", "Main.hs", "-F", "cpp"],
            ["-c", "Main.hs", "-pgmF", "cpp"],
            ["-c", "Main.hs", "-optF-DHAVE_X"],
            ["-c", "Main.hs", "-optF", "-DHAVE_X"],
            ["-c", "Main.hs", "-Iinclude"],
            ["-c", "Main.hs", "-ddump-cmm"],
            ["-c", "Main.hs", "-ddump-cmm-raw"],
        ):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    ca(argv)

    def test_negative_cmm_and_hsig_lanes_name_themselves(self):
        pure = ["-c", "selfloop.cmm", "-no-hs-main"]
        pure_dump = ["-c", "T24224.cmm", "-no-hs-main", "-ddump-cmm",
                     "-dsuppress-all", "-dsuppress-uniques"]
        mixed = ["-o", "p", "PopCnt.hs", "PopCnt_cmm.cmm"]
        for argv in (pure, pure_dump, mixed):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(adapter.AdapterError, "[Cc]mm"):
                    ca(argv)
        with self.assertRaisesRegex(adapter.AdapterError, "Backpack|hsig"):
            ca(["-c", "Main.hsig"])

if __name__ == "__main__":
    unittest.main()
