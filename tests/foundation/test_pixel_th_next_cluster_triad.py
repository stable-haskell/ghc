# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the th/quotes
FAIL:COMPILE adapter + quote-mask-parity remediation (testsuite-pixel
Slot 5, Batch 70).

Cluster (``th/`` + ``quotes/`` on ``jvm-temurin/normal`` at
``matrix:eb61c3980``): 168 ``FAIL`` rows, of which 59 are
single-module ``compile`` / ``compile_fail`` tests whose every member
carries ``-XTemplateHaskell`` (or ``-XTemplateHaskellQuotes``) plus
``-package template-haskell`` via the upstream ``all.T``
``extra_hc_opts``. Two general blockers sat in front of every one of
them (reproduced live at HEAD against the pinned GHC 9.14.1 source):

1. Adapter refusal (``scripts/ghc_testsuite_compiler_adapter.py``):
   ``compile_arguments`` fail-closed on every ``-X...`` token, so the
   exact harness argv for each of the 59 tests died with
   ``unsupported compiler flag`` before any compiler stage ran --
   including the two currently-passing Slot-2 flips (``th:T3467``,
   ``th:T4124``), whose recorded matrix PASS would regress to FAIL
   under the current wiring. The downstream driver
   (``scripts/ghc_jvm.py`` ``extra_frontend_args``) already forwards
   ``-X`` tokens verbatim and the pinned real-GHC frontend validates
   them loudly, so the adapter was the sole inconsistent stage. The
   fix forwards ``-X<Name>`` / ``-XNo<Name>`` toggles with a leading
   uppercase letter (JVM ``-Xss`` / ``-Xmx`` shapes and bare ``-X``
   stay refused) and exactly ``-package template-haskell`` -- the one
   boot support library the pinned frontend already resolves; every
   other ``-package`` value still refuses per the maintained pin.

2. Quote-mask divergence (``scripts/ghc_jvm.py`` + ``frontend/src/
   GhcJvm/Frontend/PureThSplice.hs``): the in-JVM lane blanks
   quotation bodies and declaration binders before the banned scan
   (``PureThQuoteMask``), but the Python cold lane and the Haskell
   hook scanned the raw/expanded gate text. ``T3467`` (``sizeOf``
   inside ``[| |]``), ``T4124`` (``Storable`` in a declaration
   quote) and ``T10638`` (``foreign import`` inside ``[d| |]``) are
   quotation data the oracle never executes, so Java admits them
   while Python/Haskell refused -- and the cold-lane ``gate_tree``
   fast-fail decides before the in-JVM lane ever runs. The fix ports
   the ``PureThQuoteMask`` algorithm to both mirrors (quote bodies +
   declaration binders, nested executable splices verbatim,
   unclosed shapes bail visible). A 590-file sweep over ``th/`` +
   ``quotes/`` + ``quasiquotation/`` flips exactly those three,
   with zero verdict or reason changes anywhere else.

Regression legs: the exact failing-first shapes -- the 7 harness
argvs refused before the fix forward after with order preserved;
``T3467`` / ``T4124`` / ``T10638`` refused before with the recorded
category/symbol and admit after on all three mirrors; the banned
tables, refusal formats, and verdict order are untouched (the sweep
pins byte-identical refusal reasons on the other 76 refused files).

Positive (+) legs: the real pinned single-module sources admit
through the real Java gate, the real Python cold-lane gate, and the
real Haskell hook; the 7 harness argvs forward through the real
adapter; the real ``TH_bracket1`` / ``TH_scope`` / ``T3467`` /
``T16976`` sources compile through the real frontend to JSTG with
exactly the forwarded flag shape; the real pinned ``T10638`` fails
in the real frontend with the golden ``GHC-95774`` diagnostic; the
stock oracle ``ghc`` compiles the admitted samples (independent
oracle, skipped when no oracle ``ghc`` is on PATH).

Negative (-) legs: JVM ``-Xss`` / ``-Xmx``, bare ``-X``,
lowercase ``-Xfoo``, trailing-newline smuggling, ``-package``
anything-but-``template-haskell`` (including bare ``-package``),
``-O3`` and unknown flags still refuse at
the adapter (``-c`` now rides: Batch 82 Slot 4c forwards the exact
upstream should_compile compile-only shape; ``-ddump-simpl`` now
rides too: batch5 forwards the evidenced unbounded dump -- see the
batch5 triad); nested ``$(runIO ...)``,
unknown quasi-quoters, FFI in
executed splices, empty splices and unclosed quotes still fail
closed with attribution on every mirror; ``-package containers``
(``T10796a``/``T10796b``) and ``-ddump-splices`` members stay out of
scope and keep refusing at the adapter (documented, not weakened).

Execution note: adapter legs are in-process (milliseconds); Python
gate legs are in-process; Java legs run one ``javac`` + one ``java``
probe over the built classes (milliseconds per file); Haskell legs
compile the two real hook modules with the pinned oracle GHC once
(minutes) then probe in milliseconds; frontend legs run the real
``ghc-jvm-frontend`` per file (seconds); stock legs run the oracle
``ghc -fno-code`` per file (seconds).

Contract note: ``tests/e2e/test_ghc_testsuite_compiler_adapter.py``
pins evolve only by contract expansion, never by weakening -- the
exact-spelling refusal tests keep passing with the evidenced
spellings moved out (``-ddump-simpl`` in batch5); the ``HELPERS``
adapter hash binding is refreshed for the intended edit (precedent
``91f9a3325``). Batch 82 Slot 4c intentionally moves ``-c`` out of
those refusal pins (e2e
``test_supplied_native_package_and_unknown_flags_refuse``
plus the two legs above): the upstream should_compile compile-only
shape now forwards, which is a contract expansion with its own
triad, not a weakened expectation. Batch 82 cluster 5 likewise moves
the evidenced dump ``-ddump-simpl`` and the default TEST_HC_OPTS
members (``-rtsopts``, ``-no-user-package-db``,
``-fshow-warning-groups``, ``-Werror=compat``,
``-dno-debug-output``) out of the refusal pins below, with their own
triad. Nothing in the Slot-2
(``test_p3_th_compile_triad.py``), Slot-5
(``test_p3_th_compile_timeout_triad.py``,
``test_pixel_th_cluster_triad.py``) or Java ``PureThQuoteMask``
contracts changes: the three flipped files were already admitted by
Java, and every crafted leg there passes unmodified.

Batch 71 follow-up (same file, additive only): the adapter still
refused whole exact-spelling classes the remaining th/quotes/
deriving ``compile`` goldens are recorded under (``-dsuppress-uniques``
x74 in ``th/`` + 8 in ``deriving/should_compile``,
``-ddump-splices`` x56, ``-ddump-deriv`` x8, ``-ddump-tc``,
``-dsuppress-idinfo`` / ``-dno-typeable-binds``,
``-dppr-debug``, ``-fdefer-type-errors``, ``-fdiagnostics-show-caret``,
``-fenable-th-splice-warnings``, ``-fno-max-valid-hole-fits``), so the
official-path harness died with ``unsupported compiler flag`` before
any stage for e.g. ``th:T24074``, ``th:TH_Roles2``,
``deriving/should_compile:T17240``, ``quotes:LiftErrMsgDefer``,
``quotes:QQError``. The fix forwards exactly those evidenced
spellings (normalization + oracle-compared dumps + diagnostic
toggles); the pinned real-GHC frontend honors each with
stock-identical semantics (dumps emitted, JSTG still produced,
deferral honored). Unevidenced unbounded dumps
(``-ddump-tc-trace``), the interpreter toggle
(``-fexternal-interpreter``), spelling variants, and the native
baseline pins keep refusing (``-ddump-simpl`` left this list in
batch5 -- the evidenced dump now rides; multi-source ``T10267``
keeps refusing on the plain-link profile). Batch 82's adapter
mega-cluster separately
promotes exact ``-fobject-code`` to a forwarded codegen spelling
(batch2 triad: the JVM compile-only shape already emits object code,
so it is a no-op the pinned frontend honors). No new product CLI
flags; no per-test content.
"""

import importlib.util as _ilu
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ADAPTER = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
HOOK_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "driver" / "PureThPhaseHook.java")
QUOTE_MASK_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                   / "compiler" / "driver" / "PureThQuoteMask.java")
HOOK_HS = REPO / "frontend" / "src" / "GhcJvm" / "Frontend" / "PureThSplice.hs"
DRIVER_PY = REPO / "scripts" / "ghc_jvm.py"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TH = PINNED / "testsuite" / "tests" / "th"
PIN_QUOTES = PINNED / "testsuite" / "tests" / "quotes"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"


def _load_adapter():
    spec = _ilu.spec_from_file_location("th_next_adapter", str(ADAPTER))
    mod = _ilu.module_from_spec(spec)
    sys.modules["th_next_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_ghc_jvm():
    spec = _ilu.spec_from_file_location("th_next_ghc_jvm", str(DRIVER_PY))
    mod = _ilu.module_from_spec(spec)
    sys.modules["th_next_ghc_jvm"] = mod
    spec.loader.exec_module(mod)
    return mod


# The exact upstream harness argv shape (TEST_HC command line:
# per-test output + source, harness -O0 default slot, -v0, then the
# all.T extra_hc_opts) for the representative batch.
HARNESS_ARGVS = (
    ("quotes:TH_bracket1",
     ["-o", "TH_bracket1", "TH_bracket1.hs",
      "-O0", "-v0", "-XTemplateHaskellQuotes",
      "-package", "template-haskell"]),
    ("quotes:TH_scope",
     ["-o", "TH_scope", "TH_scope.hs",
      "-O0", "-v0", "-XTemplateHaskellQuotes",
      "-package", "template-haskell"]),
    ("quotes:TH_reifyType1",
     ["-o", "TH_reifyType1", "TH_reifyType1.hs",
      "-O0", "-v0", "-XTemplateHaskellQuotes",
      "-package", "template-haskell"]),
    ("th:T3467",
     ["-o", "T3467", "T3467.hs",
      "-O0", "-v0", "-XTemplateHaskell",
      "-package", "template-haskell"]),
    ("th:T10638",
     ["-o", "T10638", "T10638.hs",
      "-O0", "-v0", "-XTemplateHaskell",
      "-package", "template-haskell"]),
    ("th:T16976",
     ["-o", "T16976", "T16976.hs",
      "-O0", "-XTemplateHaskell",
      "-package", "template-haskell"]),
    ("th:T4124",
     ["-o", "T4124", "T4124.hs",
      "-O0", "-v0", "-XTemplateHaskell",
      "-package", "template-haskell"]),
)

# Batch 71 follow-up cluster: the remaining exact flag shapes the
# th/quotes/deriving ``compile`` goldens are recorded under. Every
# argv mirrors a live ``all.T`` entry (flag order preserved):
# - ``-dsuppress-uniques`` / ``-ddump-splices`` (``th:T24074``,
#   ``th:T5217``, ``th:T5290``, ``th:T5508``, ...),
# - ``-ddump-tc`` / ``-dsuppress-uniques`` (``th:TH_Roles2``),
# - ``-ddump-deriv`` / ``-dsuppress-uniques``
#   (``deriving/should_compile:T17240`` and 7 siblings),
# - ``-dsuppress-idinfo`` / ``-dno-typeable-binds``
#   (``deriving/should_compile:T17339`` -- minus ``-ddump-simpl``,
#   which rides since batch5; see the batch5 triad),
# - ``-dppr-debug`` (``deriving/should_run:T20371``),
# - ``-fenable-th-splice-warnings`` (``th:T17270b``),
# - ``-fdefer-type-errors`` (``quotes:LiftErrMsgDefer``),
# - ``-fdiagnostics-show-caret`` (``quotes:QQError``,
#   ``th:QQTopError``),
# - ``-fno-max-valid-hole-fits`` (``th:T10267`` flag shape on a
#   single-source argv; the live ``T10267`` harness passes two
#   positionals and keeps refusing on the link profile).
CLUSTER_FLAG_ARGVS = (
    ("th:T24074",
     ["-o", "T24074", "T24074.hs",
      "-O0", "-v0", "-dsuppress-uniques", "-ddump-splices"]),
    ("th:TH_Roles2",
     ["-o", "TH_Roles2", "TH_Roles2.hs",
      "-O0", "-v0", "-ddump-tc", "-dsuppress-uniques"]),
    ("deriving/should_compile:T17240",
     ["-o", "T17240", "T17240.hs",
      "-O0", "-v0", "-ddump-deriv", "-dsuppress-uniques"]),
    ("deriving/should_compile:T17339",
     ["-o", "T17339", "T17339.hs",
      "-O0", "-v0", "-dsuppress-idinfo", "-dno-typeable-binds"]),
    ("deriving/should_run:T20371",
     ["-o", "T20371", "T20371.hs",
      "-O0", "-v0", "-dppr-debug"]),
    ("th:T17270b",
     ["-o", "T17270b", "T17270b.hs",
      "-O0", "-v0", "-fenable-th-splice-warnings"]),
    ("quotes:LiftErrMsgDefer",
     ["-o", "LiftErrMsgDefer", "LiftErrMsgDefer.hs",
      "-O0", "-v0", "-XTemplateHaskellQuotes",
      "-package", "template-haskell", "-fdefer-type-errors"]),
    ("quotes:QQError",
     ["-o", "QQError", "QQError.hs",
      "-O0", "-v0", "-fdiagnostics-show-caret"]),
    ("th:T10267-flags",
     ["-o", "T10267", "T10267.hs",
      "-O0", "-v0", "-fno-max-valid-hole-fits", "-dsuppress-uniques"]),
)

# Exact spellings that keep refusing: unevidenced unbounded dumps,
# spelling variants, the interpreter toggle, and the maintained
# refusal pins. (Batch 82 mega-cluster: "-fobject-code" now rides as
# an exact codegen spelling in the batch2 triad and left this list.
# Batch 82 cluster 5: "-ddump-simpl", "-rtsopts",
# "-no-user-package-db", "-fshow-warning-groups", "-Werror=compat"
# and "-dno-debug-output" now ride as evidenced spellings in the
# batch5 triad and left this list.)
STILL_REFUSED_FLAGS = (
    # Exact -ddump-json rides since 087249ece (see
    # test_pixel_ddump_json_triad.py); only =payload refuses here.
    "-ddump-json=payload", "-dcore-lint=yes",
    "-dasm-lint", "--ghc-arg",
    "-fexternal-interpreter", "-fPIC", "-O3",
)
# -c rode above until Batch 82 Slot 4c: the upstream should_compile
# shape (-c, no link) now forwards, so it is covered by the
# test_pixel_c_compileonly_cluster_triad contract instead.

# The quote-mask flip set: refused before the fix with the recorded
# category/symbol, admitted after on every mirror.
FLIPPED = (
    ("T3467.hs", "CatStorable", "sizeOf"),
    ("T4124.hs", "CatStorable", "Storable"),
    ("T10638.hs", "CatForeignImport", "foreign import"),
)

# Representative members that refuse before and after, with the
# recorded category and symbol fragment.
STILL_REFUSED = (
    ("T2700.hs", "CatRunIO", "runIO"),
    ("T3319.hs", "CatForeignPtr", "Foreign.Ptr"),
    ("T13473.hs", "CatRunIO", "quasiquoter quoter"),
    ("T10891.hs", "CatRunIO", "runIO"),
)

# Crafted boundary shapes: (label, source, True(admit)/False(refuse),
# expected category-or-symbol fragment when refused).
CRAFTED = (
    ("quote-blanked-sizeof",
     "module M where\nimport Language.Haskell.TH\nimport Foreign\n"
     "sizeq n = [| sizeOf (undefined :: $(conT n)) |]\n",
     True, ""),
    ("quote-blanked-foreign-import",
     "module M where\nimport Language.Haskell.TH\n"
     "test1 = $(do (ds@[d| foreign import prim \"t\" f :: Int# -> Int# |]) <- undefined\n"
     "             undefined)\n",
     True, ""),
    ("binder-blanked-storable",
     "module M where\nimport Language.Haskell.TH\n"
     "class Storable a\n"
     "v = $(do x <- [| 1 |]\n"
     "         return (LitE (IntegerL 1)))\n",
     True, ""),
    ("nested-spliced-runio",
     "module M where\nimport Language.Haskell.TH\n"
     "v = $(f [| $(runIO (return 1)) |])\n",
     False, "[CatRunIO]"),
    ("blessed-runtime-qq",
     "module M where\nx = [sql|select 1|]\n",
     True, ""),
    ("unknown-quoter-exec",
     "module M where\nx = [evil|payload|]\n",
     False, "quasiquoter evil"),
    ("nested-quoter-keeps-name",
     "module M where\nx = [| f [evil|hi|] |]\n",
     False, "evil"),
    ("unclosed-quote",
     "module M where\nx = [| 1 +\n",
     False, "unclosed quasiquoter"),
    ("empty-splice",
     "module M where\nx = $( )\n",
     False, "empty splice"),
    ("data-instance-not-binder",
     "module M where\nimport Language.Haskell.TH\n"
     "data instance Foo Int = MkFoo\nv = $(runIO (return 1))\n",
     False, "[CatRunIO]"),
    ("spliceless-runq",
     "module M where\nimport Language.Haskell.TH\n"
     "main = runQ [| 1 + 2 |] >>= print\n",
     True, ""),
)

PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Optional;

public class ThNextProbe {
  static void verdict(String name, Path p) throws Exception {
    String src = Files.readString(p);
    Optional<DriverPhaseHooks.HookRefusal> r =
        PureThPhaseHook.evaluateSource(name, src);
    System.out.println(name
        + (r.isEmpty() ? " => ADMIT" : " => REFUSED " + r.get().reason()));
  }

  static void crafted(String id) {
    String src;
    switch (id) {
      case "quote-blanked-sizeof" -> src =
          "module M where\nimport Language.Haskell.TH\nimport Foreign\n"
          + "sizeq n = [| sizeOf (undefined :: $(conT n)) |]\n";
      case "nested-spliced-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "v = $(f [| $(runIO (return 1)) |])\n";
      case "unknown-quoter-exec" -> src =
          "module M where\nx = [evil|payload|]\n";
      case "unclosed-quote" -> src =
          "module M where\nx = [| 1 +\n";
      case "empty-splice" -> src =
          "module M where\nx = $( )\n";
      case "spliceless-runq" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "main = runQ [| 1 + 2 |] >>= print\n";
      default -> throw new IllegalArgumentException("unknown: " + id);
    }
    Optional<DriverPhaseHooks.HookRefusal> r =
        PureThPhaseHook.evaluateSource("M", src);
    System.out.println(id
        + (r.isEmpty() ? " => ADMIT" : " => REFUSED " + r.get().reason()));
  }

  public static void main(String[] args) throws Exception {
    switch (args[0]) {
      case "files" -> {
        for (int k = 1; k < args.length; k++) {
          Path p = Path.of(args[k]);
          verdict(p.getFileName().toString(), p);
        }
      }
      case "crafted" -> {
        for (int k = 1; k < args.length; k++) {
          crafted(args[k]);
        }
      }
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
"""

CHECK_HS = """-- SPDX-License-Identifier: Apache-2.0
-- Discriminator for the quote-mask parity rule, generated by
-- test_pixel_th_next_cluster_triad.py into scratch; never committed.
module Main (main) where

import GhcJvm.Frontend.PhaseHooks (PhaseHookRefusal (..))
import GhcJvm.Frontend.PureThSplice (pureThSpliceHook)
import System.Environment (getArgs)

verdict :: FilePath -> IO ()
verdict path = do
  src <- readFile path
  let name = reverse (takeWhile (/= '/') (reverse path))
  case pureThSpliceHook name src of
    Right _ -> putStrLn (name ++ " => ADMIT")
    Left refusal ->
      putStrLn (name ++ " => REFUSED " ++ phrReason refusal)

crafted :: String -> IO ()
crafted ident = do
  let src = case ident of
        "quote-blanked-sizeof" ->
          "module M where\\nimport Language.Haskell.TH\\nimport Foreign\\n"
            ++ "sizeq n = [| sizeOf (undefined :: $(conT n)) |]\\n"
        "nested-spliced-runio" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "v = $(f [| $(runIO (return 1)) |])\\n"
        "unknown-quoter-exec" ->
          "module M where\\nx = [evil|payload|]\\n"
        "unclosed-quote" ->
          "module M where\\nx = [| 1 +\\n"
        "empty-splice" ->
          "module M where\\nx = $( )\\n"
        "spliceless-runq" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "main = runQ [| 1 + 2 |] >>= print\\n"
        _ -> error ("unknown: " ++ ident)
  case pureThSpliceHook "M" src of
    Right _ -> putStrLn (ident ++ " => ADMIT")
    Left refusal ->
      putStrLn (ident ++ " => REFUSED " ++ phrReason refusal)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("files" : rest) -> mapM_ verdict rest
    ("crafted" : rest) -> mapM_ crafted rest
    _ -> error "usage: probe (files|crafted) ..."
"""


def _run(argv, cwd, timeout_s, env=None):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s, env=env)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def needs_toolchain(test):
    if shutil.which("java") is None or shutil.which("javac") is None:
        test.skipTest("java/javac not on PATH")
    if not (COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir()):
        test.skipTest("compiled JVM classes missing "
                      "(make compiler-build-fast)")


def needs_pinned(test, *relpaths):
    missing = [r for r in relpaths if not (PIN_TH / r).is_file()
               and not (PIN_QUOTES / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def _pinned_ghc():
    try:
        manifest = (REPO / "artifacts" / "native-ghc" / "manifest.json")
        candidate = Path(str(__import__("json").loads(
            manifest.read_text(encoding="utf-8"))["binary_path"]))
        if candidate.is_file():
            return candidate
    except (OSError, ValueError, KeyError, TypeError):
        pass
    found = shutil.which("ghc")
    return Path(found) if found else None


class AdapterContractTest(unittest.TestCase):
    """Regression: the adapter forwards the TH flag shape and nothing else."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_toggle_table(self):
        good = ("-XTemplateHaskell", "-XTemplateHaskellQuotes",
                "-XQuasiQuotes", "-XNoImplicitPrelude", "-XDeriveFunctor",
                "-XNoMonomorphismRestriction", "-XEmptyDataDecls",
                "-XGADTs", "-XTypeFamilies", "-XMagicHash")
        for flag in good:
            with self.subTest(flag=flag):
                self.assertTrue(self.adapter._is_language_toggle(flag), flag)
        # `-XNofoo` is toggle-shaped (an unknown name the pinned
        # frontend rejects loudly), so it rides; the degenerate `-XNo`
        # refuses.
        bad = ("-X", "-Xss", "-Xss256k", "-Xmx", "-Xmx1g", "-Xfoo",
               "-X0", "-XFoo-Bar", "-XFoo\n", "-XFoo Bar", "-XFoo=1",
               "--XFoo", "-xFoo", "-XNo")
        for flag in bad:
            with self.subTest(flag=flag):
                self.assertFalse(self.adapter._is_language_toggle(flag), flag)

    def test_positive_harness_argvs_forward(self):
        # Positive (+): the exact failing-first harness argvs -- every
        # one refused before with `unsupported compiler flag` -- now
        # forward order-preserved (plus the harness -O0 default).
        for pid, argv in HARNESS_ARGVS:
            with self.subTest(pid=pid):
                self.assertEqual(self.adapter.compile_arguments(argv), argv)
        # Exact -ddump-json forwards since 087249ece (see
        # test_pixel_ddump_json_triad.py); STILL_REFUSED_FLAGS
        # keeps only its =payload form refused.
        self.assertIn("-ddump-json", self.adapter.compile_arguments(
            ["-o", "prog", "Main.hs", "-ddump-json"]))

    def test_positive_opt_default_preserved(self):
        argv = ["-o", "prog", "Main.hs",
                "-XTemplateHaskell", "-package", "template-haskell"]
        self.assertEqual(self.adapter.compile_arguments(argv),
                         ["-O0", *argv])

    def test_negative_non_th_packages_refuse(self):
        # Negative (-): only -package template-haskell rides; every
        # other value (and a missing value) still refuses, exactly
        # like the pre-existing bare -package pin.
        for pkg in ("containers", "base", "ghc-prim", "", "-v0"):
            with self.subTest(pkg=pkg):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(
                        ["-o", "prog", "Main.hs", "-package", pkg])
        with self.assertRaisesRegex(self.adapter.AdapterError,
                                    "unsupported"):
            self.adapter.compile_arguments(
                ["-o", "prog", "Main.hs", "-package"])

    def test_negative_jvm_and_spelling_variants_refuse(self):
        # Negative (-): JVM -X shapes, spelling variants, and the
        # maintained refusal pins all still fail closed. ("-ddump-simpl"
        # and "-rtsopts" left this list in batch5: the evidenced dump
        # and the default TEST_HC_OPTS link option now ride.)
        for option in ("-Xss256k", "-Xmx1g", "-X", "-Xfoo",
                       "-dcore-lint=yes", "-O3",
                       "--way=optasm", "-package"):
            with self.subTest(option=option):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(
                        ["-o", "prog", "Main.hs", option])

    def test_regression_output_dump_toggle_tables(self):
        # Regression: the Batch 71 exact-spelling tables hold exactly
        # the evidenced members -- no more (no generic namespace
        # escape), no fewer. (Batch 82 cluster 3 added the evidenced
        # ``-dsuppress-all`` / ``-dsuppress-ticks`` normalization
        # members and the ``-fno-max-refinement-hole-fits`` /
        # ``-fno-show-error-context`` / ``-fdefer-typed-holes`` /
        # ``-funclutter-valid-hole-fits`` / ``-w`` diagnostic members;
        # batch5 moved the evidenced ``-ddump-simpl`` dump out of the
        # refusal pins; the temurin-cluster-diag lane added the
        # evidenced ``-dsuppress-unfoldings`` / ``-dkeep-comments``
        # normalization members (same exactness: pinned tuple, no
        # generic escape). Refusal pins below are unchanged.)
        self.assertEqual(
            self.adapter._OUTPUT_NORMALIZATION_FLAGS,
            ("-dsuppress-uniques", "-dsuppress-idinfo",
             "-dno-typeable-binds", "-dppr-debug",
             "-dsuppress-all", "-dsuppress-ticks",
             "-dsuppress-unfoldings", "-dkeep-comments"))
        self.assertEqual(
            self.adapter._ORACLE_DUMP_FLAGS,
            ("-ddump-splices", "-ddump-deriv", "-ddump-tc"))
        self.assertEqual(
            self.adapter._DIAGNOSTIC_TOGGLES,
            ("-fdefer-type-errors", "-fdiagnostics-show-caret",
             "-fenable-th-splice-warnings", "-fno-max-valid-hole-fits",
             "-fno-max-refinement-hole-fits", "-fno-show-error-context",
             "-fdefer-typed-holes", "-funclutter-valid-hole-fits",
             "-w",
             "-fdefer-out-of-scope-variables", "-fdefer-diagnostics",
             "-fno-defer-typed-holes",
             "-fsort-by-subsumption-hole-fits"))
        # Contract expansion (pixel-adapter-residual lane): the four
        # residual diagnostic siblings above rode after this triad
        # with their own + / - / regression triad
        # (test_pixel_adapter_residual_triad); nothing was removed.

    def test_positive_cluster_flag_argvs_forward(self):
        # Positive (+): the exact failing-first harness argvs -- every
        # one refused before with `unsupported compiler flag` -- now
        # forward order-preserved (plus the harness -O0 default where
        # the all.T entry carries no -O flag).
        for pid, argv in CLUSTER_FLAG_ARGVS:
            with self.subTest(pid=pid):
                self.assertEqual(
                    self.adapter.compile_arguments(argv), argv)

    def test_negative_dump_model_and_native_pins_refuse(self):
        # Negative (-): unevidenced unbounded dumps, the interpreter
        # toggle, spelling variants, and the native-baseline pins
        # still fail closed. (Exact -fobject-code left this list for
        # the batch2 triad; the full T17339 harness argv -- which
        # carries the evidenced -ddump-simpl member -- now forwards
        # and moved to the batch5 regression triad.)
        for option in STILL_REFUSED_FLAGS:
            with self.subTest(option=option):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(
                        ["-o", "prog", "Main.hs", option])

    def test_negative_multisource_profile_refuse(self):
        # Negative (-): the live T10267 harness passes two positionals
        # (multimod_compile_fail), so it keeps refusing on the
        # single-source link profile even though every flag it carries
        # now rides.
        with self.assertRaisesRegex(self.adapter.AdapterError, "one"):
            self.adapter.compile_arguments(
                ["-o", "T10267", "T10267.hs", "T10267a.hs",
                 "-O0", "-v0", "-fno-max-valid-hole-fits",
                 "-dsuppress-uniques"])


class QuoteMaskContractTest(unittest.TestCase):
    """Regression: the mask is wired in on the Python mirror."""

    def test_regression_python_mask_wired(self):
        text = DRIVER_PY.read_text(encoding="utf-8")
        self.assertIn("def _pureth_mask_inert_quote_regions(", text)
        self.assertIn("gate = _pureth_mask_inert_quote_regions(\n"
                      "        _pureth_strip_sandboxed_deps(source))", text)
        for helper in ("_pureth_quote_kind_open_at",
                       "_pureth_named_quoter_open_at",
                       "_pureth_copy_balanced_splice",
                       "_pureth_blank_quote_body_into",
                       "_pureth_mask_quote_bodies",
                       "_pureth_mask_declaration_binders",
                       "_pureth_mask_binder_on_line"):
            self.assertIn("def %s(" % helper, text,
                          "mask helper missing: %s" % helper)
        self.assertIn("Note [PureTH quote-mask parity]", text)

    def test_regression_mask_note_refs_resolve(self):
        self.assertIn("Note [PureTH Slice 3 splice shapes]",
                      HOOK_HS.read_text(encoding="utf-8"))
        for path in (DRIVER_PY, HOOK_JAVA, QUOTE_MASK_JAVA):
            self.assertIn("Note [PureTH Slice 3 splice shapes]",
                          path.read_text(encoding="utf-8"),
                          "dangling See Note in %s" % path.name)


class PythonGateParityTest(unittest.TestCase):
    """Live legs: real corpus through the real Python cold-lane gate."""

    @classmethod
    def setUpClass(cls):
        cls.ghc_jvm = _load_ghc_jvm()

    def _verdict(self, name, src):
        hit = self.ghc_jvm.pureth_gate_source(name, src)
        return "ADMIT" if hit is None else "REFUSED " + hit

    def _pinned(self, name):
        for base in (PIN_TH, PIN_QUOTES):
            candidate = base / name
            if candidate.is_file():
                return candidate.read_text(encoding="utf-8",
                                           errors="replace")
        self.skipTest("pinned GHC source file missing: %s" % name)

    def test_positive_flipped_admit(self):
        # Positive (+): the exact failing-first shapes -- the three
        # mask flips refused before with the recorded category/symbol
        # and admit after.
        for name, _category, _symbol in FLIPPED:
            with self.subTest(member=name):
                src = self._pinned(name)
                self.assertEqual(self._verdict(name, src), "ADMIT", name)

    def test_negative_still_refused(self):
        # Negative (-): genuine compile-time effects keep refusing
        # with attribution, byte-identical to before the fix.
        for name, category, symbol in STILL_REFUSED:
            with self.subTest(member=name):
                src = self._pinned(name)
                verdict = self._verdict(name, src)
                self.assertTrue(verdict.startswith("REFUSED"), verdict)
                self.assertIn("[%s]" % category, verdict)
                self.assertIn(symbol, verdict)

    def test_crafted_matrix(self):
        for label, src, admit, fragment in CRAFTED:
            with self.subTest(shape=label):
                verdict = self._verdict("M", src)
                if admit:
                    self.assertEqual(verdict, "ADMIT", label)
                else:
                    self.assertTrue(verdict.startswith("REFUSED"), verdict)
                    self.assertIn(fragment, verdict, label)


@unittest.skipUnless(
    shutil.which("java") is not None
    and shutil.which("javac") is not None
    and (REPO / ".build" / "jvm" / "compiler").is_dir()
    and Path(os.environ.get(
        "GHC_PINNED_SRC",
        "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")).is_dir(),
    "java gate live legs need java/javac, built jvm classes, "
    "and the pinned GHC source")
class JavaGateParityTest(unittest.TestCase):
    """Live legs: real corpus through the real Java (oracle) gate."""

    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.TemporaryDirectory()
        root = Path(cls._tmp.name)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "ThNextProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        cls._classes = root / "classes"
        cls._classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        rc, _out, err = _run(
            ["javac", "-nowarn", "-cp", cp, "-d", str(cls._classes),
             str(probe_dir / "ThNextProbe.java")], root, 300)
        if rc != 0:
            raise unittest.SkipTest("triad probe javac failed: %s" % err)
        cls._cp = os.pathsep.join(
            [str(cls._classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _probe(self, mode, *args):
        rc, out, err = _run(
            ["java", "-Xmx1g", "-cp", self._cp,
             "ghcjvm.compiler.driver.ThNextProbe",
             mode, *args],
            Path(self._tmp.name), 300)
        self.assertEqual(rc, 0, err)
        verdicts = {}
        for line in out.splitlines():
            if " => " in line:
                name, verdict = line.split(" => ", 1)
                verdicts[name.strip()] = verdict.strip()
        return verdicts

    def _pinned_files(self, names):
        found = []
        for name in names:
            for base in (PIN_TH, PIN_QUOTES):
                candidate = base / name
                if candidate.is_file():
                    found.append(str(candidate))
                    break
            else:
                self.skipTest("pinned GHC source file missing: %s" % name)
        return found

    def test_positive_flipped_admit(self):
        # Positive (+): the oracle lane admits the three mask flips.
        verdicts = self._probe(
            "files", *self._pinned_files([n for n, _c, _s in FLIPPED]))
        for name, _category, _symbol in FLIPPED:
            with self.subTest(member=name):
                self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_negative_controls_refuse(self):
        # Negative (-): genuine effects refuse on the oracle lane too.
        verdicts = self._probe(
            "files", *self._pinned_files(
                [n for n, _c, _s in STILL_REFUSED]))
        for name, category, symbol in STILL_REFUSED:
            with self.subTest(member=name):
                verdict = verdicts.get(name, "")
                self.assertTrue(verdict.startswith("REFUSED"), verdict)
                self.assertIn("[%s]" % category, verdict)
                self.assertIn(symbol, verdict)

    def test_crafted_oracle_agrees(self):
        verdicts = self._probe(
            "crafted", *[label for label, _s, _a, _f in CRAFTED
                         if label in ("quote-blanked-sizeof",
                                      "nested-spliced-runio",
                                      "unknown-quoter-exec",
                                      "unclosed-quote",
                                      "empty-splice",
                                      "spliceless-runq")])
        for label, _src, admit, fragment in CRAFTED:
            if label not in verdicts:
                continue
            with self.subTest(shape=label):
                if admit:
                    self.assertEqual(verdicts[label], "ADMIT", label)
                else:
                    self.assertTrue(
                        verdicts[label].startswith("REFUSED"),
                        verdicts[label])
                    self.assertIn(fragment, verdicts[label], label)


@unittest.skipUnless(
    _pinned_ghc() is not None
    and Path(os.environ.get(
        "GHC_PINNED_SRC",
        "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")).is_dir(),
    "haskell hook live legs need the pinned oracle GHC "
    "and the pinned GHC source")
class HaskellHookParityTest(unittest.TestCase):
    """Live legs: real corpus through the real Haskell hook."""

    @classmethod
    def setUpClass(cls):
        ghc = _pinned_ghc()
        cls._tmp = tempfile.TemporaryDirectory()
        root = Path(cls._tmp.name)
        check_src = root / "ThNextCheck.hs"
        check_src.write_text(CHECK_HS, encoding="utf-8")
        cls._binary = root / "th-next-check"
        seed = _run(
            [str(ghc), "-Wall", "-Werror", "-Wcompat",
             "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-Widentities", "-Wredundant-constraints",
             "-Wmissing-export-lists",
             "-ifrontend/src", "-outputdir", str(root),
             "-c", str(REPO / "frontend" / "src" / "GhcJvm"
                       / "Frontend" / "PhaseHooks.hs"),
             "-o", str(root / "PhaseHooks.o")],
            REPO, 300)
        if seed[0] != 0:
            raise unittest.SkipTest(
                "seam seed compile failed:\n%s" % seed[2][-4000:])
        build = _run(
            [str(ghc), "-Wall", "-Werror", "-O1", "-ifrontend/src",
             "-outputdir", str(root),
             str(check_src), "-o", str(cls._binary)],
            REPO, 600)
        if build[0] != 0:
            raise unittest.SkipTest(
                "hook check build failed:\n%s" % build[2][-4000:])

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _probe(self, mode, *args):
        rc, out, err = _run([str(self._binary), mode, *args],
                            Path(self._tmp.name), 300)
        self.assertEqual(rc, 0, err)
        verdicts = {}
        for line in out.splitlines():
            if " => " in line:
                name, verdict = line.split(" => ", 1)
                verdicts[name.strip()] = verdict.strip()
        return verdicts

    def _pinned_files(self, names):
        found = []
        for name in names:
            for base in (PIN_TH, PIN_QUOTES):
                candidate = base / name
                if candidate.is_file():
                    found.append(str(candidate))
                    break
            else:
                self.skipTest("pinned GHC source file missing: %s" % name)
        return found

    def test_positive_flipped_admit(self):
        # Positive (+): the Haskell hook admits the three mask flips.
        verdicts = self._probe(
            "files", *self._pinned_files([n for n, _c, _s in FLIPPED]))
        for name, _category, _symbol in FLIPPED:
            with self.subTest(member=name):
                self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_negative_controls_refuse(self):
        # Negative (-): genuine effects refuse on the Haskell hook too.
        verdicts = self._probe(
            "files", *self._pinned_files(
                [n for n, _c, _s in STILL_REFUSED]))
        for name, category, symbol in STILL_REFUSED:
            with self.subTest(member=name):
                verdict = verdicts.get(name, "")
                self.assertTrue(verdict.startswith("REFUSED"), verdict)
                self.assertIn("[%s]" % category, verdict)
                self.assertIn(symbol, verdict)

    def test_crafted_hook_agrees(self):
        verdicts = self._probe(
            "crafted", *[label for label, _s, _a, _f in CRAFTED
                         if label in ("quote-blanked-sizeof",
                                      "nested-spliced-runio",
                                      "unknown-quoter-exec",
                                      "unclosed-quote",
                                      "empty-splice",
                                      "spliceless-runq")])
        for label, _src, admit, fragment in CRAFTED:
            if label not in verdicts:
                continue
            with self.subTest(shape=label):
                if admit:
                    self.assertEqual(verdicts[label], "ADMIT", label)
                else:
                    self.assertTrue(
                        verdicts[label].startswith("REFUSED"),
                        verdicts[label])
                    self.assertIn(fragment, verdicts[label], label)


class FrontendConsumptionTest(unittest.TestCase):
    """Positive (+): the forwarded flag shape compiles end to end."""

    def test_positive_frontend_emits_jstg(self):
        # The real frontend consumes exactly the flag shape the
        # adapter now forwards and emits JSTG for the admitted
        # single-module corpus members.
        needs_frontend(self)
        cases = (
            ("TH_bracket1.hs", PIN_QUOTES,
             ["-XTemplateHaskellQuotes", "-package", "template-haskell"]),
            ("TH_scope.hs", PIN_QUOTES,
             ["-XTemplateHaskellQuotes", "-package", "template-haskell"]),
            ("T3467.hs", PIN_TH,
             ["-XTemplateHaskell", "-package", "template-haskell"]),
            ("T16976.hs", PIN_TH,
             ["-XTemplateHaskell", "-package", "template-haskell"]),
        )
        for name, base, flags in cases:
            with self.subTest(member=name):
                if not (base / name).is_file():
                    self.skipTest("pinned GHC source file missing: %s"
                                  % name)
                with tempfile.TemporaryDirectory() as tmp:
                    stage = Path(tmp)
                    shutil.copy2(base / name, stage / name)
                    jstg = stage / "jstg"
                    jstg.mkdir()
                    rc, out, err = _run(
                        [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                         "-v0", "-no-link", *flags,
                         "-outputdir", str(stage / "ghc"),
                         "-i" + str(stage), name],
                        stage, 300)
                    self.assertEqual(rc, 0, (out or "") + (err or ""))
                    stem = name[:-len(".hs")]
                    self.assertTrue((jstg / (stem + ".jstg.json")).is_file(),
                                    name)

    def test_negative_frontend_rejects_golden_failure(self):
        # Negative (-): the admitted compile_fail member still fails
        # in the real frontend with the golden GHC-95774 diagnostic.
        needs_frontend(self)
        needs_pinned(self, "T10638.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN_TH / "T10638.hs", stage / "T10638.hs")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                 "-v0", "-no-link", "-XTemplateHaskell",
                 "-package", "template-haskell",
                 "-outputdir", str(stage / "ghc"),
                 "-i" + str(stage), "T10638.hs"],
                stage, 300)
            self.assertNotEqual(rc, 0, "T10638 must fail: %s" % (out or ""))
            self.assertIn("GHC-95774", (out or "") + (err or ""))


class FrontendFlagHonoringTest(unittest.TestCase):
    """Positive (+): the pinned frontend honors every newly forwarded
    flag with stock-identical semantics, so the adapter no longer
    needs to refuse what the oracle compares."""

    def _stage(self, tmp, name, source):
        stage = Path(tmp)
        (stage / name).write_text(source, encoding="utf-8")
        jstg = stage / "jstg"
        jstg.mkdir()
        return stage, jstg

    def test_positive_dump_flags_emit_stock_dumps(self):
        # -ddump-splices / -dsuppress-uniques on a TH splice and
        # -ddump-deriv / -dsuppress-uniques on a deriving unit: the
        # dumps the goldens record appear, JSTG is still emitted.
        needs_frontend(self)
        cases = (
            ("Splice.hs",
             "module Splice where\n"
             "import Language.Haskell.TH\n"
             "fortyTwo :: Int\n"
             "fortyTwo = $(litE (integerL 42))\n",
             ["-XTemplateHaskell", "-package", "template-haskell",
              "-dsuppress-uniques", "-ddump-splices"],
             "Splicing"),
            ("Deriv.hs",
             "module Deriv where\n"
             "data Box a = MkBox a deriving (Eq, Show)\n",
             ["-ddump-deriv", "-dsuppress-uniques"],
             "Derived"),
        )
        for name, source, flags, marker in cases:
            with self.subTest(member=name):
                with tempfile.TemporaryDirectory() as tmp:
                    stage, jstg = self._stage(tmp, name, source)
                    rc, out, err = _run(
                        [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                         "-v0", "-no-link", *flags,
                         "-outputdir", str(stage / "ghc"),
                         "-i" + str(stage), name],
                        stage, 300)
                    combined = (out or "") + (err or "")
                    self.assertEqual(rc, 0, combined)
                    self.assertIn(marker, combined, name)
                    stem = name[:-len(".hs")]
                    self.assertTrue(
                        (jstg / (stem + ".jstg.json")).is_file(), name)

    def test_positive_defer_toggle_defers(self):
        # -fdefer-type-errors turns the hard error into a deferred
        # warning with exit 0, exactly like stock; without it the
        # same unit fails. Mirrors quotes:LiftErrMsgDefer.
        needs_frontend(self)
        source = ("module Defer where\n"
                  "bad :: Int\n"
                  "bad = \"not an int\"\n")
        with tempfile.TemporaryDirectory() as tmp:
            stage, jstg = self._stage(tmp, "Defer.hs", source)
            rc, out, err = _run(
                [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                 "-v0", "-no-link", "-fdefer-type-errors",
                 "-outputdir", str(stage / "ghc"),
                 "-i" + str(stage), "Defer.hs"],
                stage, 300)
            combined = (out or "") + (err or "")
            self.assertEqual(rc, 0, combined)
            self.assertIn("deferred-type-errors", combined)
        with tempfile.TemporaryDirectory() as tmp:
            stage, jstg = self._stage(tmp, "Defer.hs", source)
            rc, out, err = _run(
                [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                 "-v0", "-no-link",
                 "-outputdir", str(stage / "ghc"),
                 "-i" + str(stage), "Defer.hs"],
                stage, 300)
            combined = (out or "") + (err or "")
            self.assertNotEqual(rc, 0, "undeferred error must fail")
            self.assertIn("GHC-83865", combined)


class StockOracleTest(unittest.TestCase):
    """Independent oracle: stock GHC judges the same sources."""

    def test_positive_stock_compiles_admitted(self):
        # The stock oracle compiles the admitted compile members, so
        # the pixel FAILs are backend-side, not source-side.
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no oracle ghc on PATH")
        for name, base, flags in (
                ("TH_bracket1.hs", PIN_QUOTES,
                 ["-XTemplateHaskellQuotes", "-package", "template-haskell"]),
                ("T3467.hs", PIN_TH,
                 ["-XTemplateHaskell", "-package", "template-haskell"]),
                ("T16976.hs", PIN_TH,
                 ["-XTemplateHaskell", "-package", "template-haskell"])):
            with self.subTest(member=name):
                if not (base / name).is_file():
                    self.skipTest("pinned GHC source file missing: %s"
                                  % name)
                with tempfile.TemporaryDirectory() as tmp:
                    stage = Path(tmp)
                    shutil.copy2(base / name, stage / name)
                    rc, out, err = _run(
                        [str(ghc), "-fno-code", "-v0", *flags, name],
                        stage, 300)
                    self.assertEqual(rc, 0, (out or "") + (err or ""))

    def test_negative_stock_rejects_golden_failure(self):
        # The stock oracle rejects T10638 with the golden GHC-95774
        # diagnostic, matching the frontend leg above.
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no oracle ghc on PATH")
        needs_pinned(self, "T10638.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN_TH / "T10638.hs", stage / "T10638.hs")
            rc, out, err = _run(
                [str(ghc), "-fno-code", "-v0", "-XTemplateHaskell",
                 "-package", "template-haskell", "T10638.hs"],
                stage, 300)
            self.assertNotEqual(rc, 0, "stock must reject T10638")
            self.assertIn("GHC-95774", (out or "") + (err or ""))


if __name__ == "__main__":
    unittest.main()

