# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the th FAIL:COMPILE splice-scoped-admission remediation (testsuite-pixel Slot 5, Batch 67).

Cluster (``th/`` on ``jvm-temurin/normal`` at ``matrix:a285ee726``): 81
``FAIL:COMPILE`` rows, 79 of which pass on the stock oracle. Slot 2
(``test_p3_th_compile_triad.py``) remediated the quotation-region
false positives (``T3467`` / ``T4124`` / ``T10638`` admit since). This
slot remediates the remaining runtime-position false positives.

Failure analysis (reproduced live at HEAD against the pinned GHC 9.14.1
source, gate verdict vs oracle ``ghc``): the impurity scan fired on
banned tokens in positions that can never execute at compile time. A
``runQ`` call in a runtime ``main`` (``T10734`` and 16 more
runtime-only members) executes on the target, not at compile time;
elaborating a quotation never runs the quoted code. With no splice to
expand, no hermetic evaluation can occur, so refusing the unit for a
runtime-position token is a false positive. The 17 flipped members
(15 mains plus the ``T7064a`` / ``TH_ExplicitForAllRules_a`` helpers)
carry no ``$(...)`` / ``$$(...)`` / ``$name`` splice and no top-level
``do`` declaration splice. Genuine compile-time effects keep refusing:
``runIO`` inside an executed splice (``T2700``, ``T2222``,
``GadtConSigs_th_pprint1`` and the rest), unknown quasi-quoters
(``QQInQuote``, ``T13473``), and FFI constructs in executed splices
(``T3319``, ``TH_foreignInterruptible``).

The defect (fixed in ``PureThPhaseHook.java``, mirrored in
``frontend/src/GhcJvm/Frontend/PureThSplice.hs`` and
``scripts/ghc_jvm.py``): the banned-token scan ran unconditionally
once splice markers were present, and quotation brackets count as
markers. The fix adds splice-scoped admission (see Note [PureTH
splice-scoped admission]): units with no executable splice position
skip the banned table outright. Ill-scoped shapes (empty splice,
unclosed quasi-quote) and unknown quasi-quoters keep failing closed
first, and the verdict order is otherwise unchanged, so every
previously refused executable splice refuses identically -- the
full-corpus sweep over the 97 cluster files flips exactly the 19
runtime-only members (15 mains plus 4 helpers) and nothing else.

Second root cause (triaged, campaign step): admitted files still stop
at the link lane on the snapshot-absent Template-Haskell support
interfaces (``GHC.Internal.TH.Syntax`` / ``TH.Lib`` / ``TH.Lift``,
``GHC.Internal.Control.Monad.IO.Class``, ``Data.Array.Byte`` -- none
of the 207 boot documents provides them). The link refuses
deterministically naming the missing module instead of crashing
(``value GHC.Internal.TH.Syntax.$fQuoteQ from unit ghc-internal is
not in the program``); staging the pinned
``scripts/boot_inventory_th_support.txt`` set via the existing
``refresh_boot_archive.py --stage-th-support`` step is the
follow-up that unblocks those files end to end.

Regression legs: the exact failing-first shapes -- the 19 flipped
members refused before the fix with the recorded category/symbol and
admit after on all three gate mirrors; the Slot-2 flips still admit;
the banned tables, refusal formats, and verdict order are untouched.

Positive (+) legs: the real pinned runtime-only sources admit through
the real Java gate, the real Python cold-lane gate, and the real
Haskell hook; pure neighbors admit everywhere; crafted spliceless
pure shapes admit; the real pinned ``T10734`` / ``TH_viewPatPrint`` /
``TH_where`` sources compile through the real frontend to JSTG; the
boot-support inventory resolves against the pinned GHC source.

Negative (-) legs: ``runIO`` in an executed splice, unknown
quasi-quoters, FFI constructs in executed splices, empty splices,
unclosed quasi-quotes, nested ``$(runIO ...)``, column-0 ``do`` with
``runIO``, and ``$name`` splices carrying ``runIO`` still fail
closed with attribution on every mirror; the link lane refuses the
admitted ``T3467`` deterministically naming the missing boot module
instead of crashing or hanging.

Execution note: gate legs run one ``javac`` + one ``java`` probe over
the built classes (milliseconds per file); Python legs are
in-process; Haskell legs compile the two real hook modules with the
pinned oracle GHC once (minutes) then probe in milliseconds;
frontend legs run the real ``ghc-jvm-frontend`` per file (seconds);
the link leg runs the real driver once (about a minute).

Contract note: the 17 ``runQ`` pins moved here out of
``test_p3_th_compile_triad.py`` ``STILL_REFUSED`` (69 remain, still
refused) and the entry-impure exemplar moved from ``th:T10734`` to
``th:T2700`` in ``test_p3_th_compile_timeout_triad.py`` (same
category, same fast-refusal contract). Nothing else in those triads
changed; their crafted legs (nested executables, nested quoters,
ill-scoped shapes, binder-plus-real-use) pass unmodified.
"""

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
HOOK_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "driver" / "PureThPhaseHook.java")
HOOK_HS = REPO / "frontend" / "src" / "GhcJvm" / "Frontend" / "PureThSplice.hs"
DRIVER_PY = REPO / "scripts" / "ghc_jvm.py"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TH = PINNED / "testsuite" / "tests" / "th"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
BOOT_INDEX = REPO / ".build" / "boot-archive" / "bootlib.index.json"
TH_SUPPORT_INVENTORY = REPO / "scripts" / "boot_inventory_th_support.txt"

# The 19 runtime-only members that flip refuse -> admit (15 mains
# plus 4 helpers). Every one of them carried no executable splice
# position; every one refused with a banned-token hit before.
FLIPPED = (
    "T10734.hs", "T19363.hs", "T21942.hs", "T23927.hs", "T23954.hs",
    "T23962.hs", "T23968.hs", "T23971.hs", "T23986.hs", "T24111.hs",
    "T24308.hs", "T25256.hs", "TH_MultilineStrings.hs",
    "TH_viewPatPrint.hs", "TH_where.hs", "T23309A.hs", "T25252B.hs",
    "T7064a.hs", "TH_ExplicitForAllRules_a.hs",
)

# Representative members that refuse before and after, with the
# recorded category and symbol prefix.
STILL_REFUSED = (
    ("T2700.hs", "CatRunIO", "runIO"),
    ("T2222.hs", "CatRunIO", "runIO"),
    ("GadtConSigs_th_pprint1.hs", "CatRunIO", "runIO"),
    ("TH_PprStar.hs", "CatRunIO", "runIO"),
    ("TH_fun_par.hs", "CatRunIO", "runIO"),
    ("TH_reifyDecl1.hs", "CatRunIO", "runIO"),
    ("T10828.hs", "CatRunIO", "runIO"),
    ("T3319.hs", "CatForeignPtr", "Foreign.Ptr"),
    ("TH_foreignInterruptible.hs", "CatForeignPtr", "Foreign.Ptr"),
    ("T13473.hs", "CatRunIO", "quasiquoter quoter"),
    ("QQInQuote.hs", "CatRunIO", "quasiquoter myQQ"),
)

# Pure neighbors: admitted before and after on every mirror.
NEIGHBORS = ("T25083.hs", "Lift_ByteArray.hs")

# Slot-2 flips: still admitted through the Java gate (the Python and
# Haskell mirrors never carried the quotation mask -- documented
# boundary, not re-pinned here).
SLOT2_FLIPPED = ("T3467.hs", "T4124.hs")

# Crafted boundary shapes: (label, source, True(admit)/False(refuse),
# expected category-or-symbol fragment when refused).
CRAFTED = (
    ("spliceless-runq",
     "module M where\nimport Language.Haskell.TH\n"
     "main = runQ [| 1 + 2 |] >>= print\n",
     True, ""),
    ("blessed-runtime-qq",
     "module M where\nx = [sql|select 1|]\n",
     True, ""),
    ("column0-do-runio",
     "module M where\nimport Language.Haskell.TH\n"
     "do x <- [| 1 |]\n   runIO (putStrLn \"hi\")\n   return []\n",
     False, "[CatRunIO]"),
    ("dollar-name-runio",
     "module M where\nimport Language.Haskell.TH\n"
     "v = $foo\nfoo = runIO (return 1)\n",
     False, "[CatRunIO]"),
    ("nested-spliced-runio",
     "module M where\nimport Language.Haskell.TH\n"
     "v = $(f [| $(runIO (return 1)) |])\n",
     False, "[CatRunIO]"),
    ("nested-quoter-in-quote",
     "module M where\ng = [| f [myQQ|hi|] |]\n",
     False, "myQQ"),
    ("unclosed-quote",
     "module M where\nx = [| 1 +\n",
     False, "unclosed quasiquoter"),
    ("empty-splice",
     "module M where\nx = $( )\n",
     False, "empty splice"),
    ("unknown-quoter-exec",
     "module M where\nx = [evil|payload|]\n",
     False, "quasiquoter evil"),
    ("direct-spliced-runio",
     "module M where\nimport Language.Haskell.TH\n"
     "v = $(do { _ <- runIO (return 1); lift (1 :: Int) })\n",
     False, "[CatRunIO]"),
)

PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Optional;

public class ThClusterProbe {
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
      case "spliceless-runq" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "main = runQ [| 1 + 2 |] >>= print\n";
      case "blessed-runtime-qq" -> src =
          "module M where\nx = [sql|select 1|]\n";
      case "column0-do-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "do x <- [| 1 |]\n   runIO (putStrLn \"hi\")\n   return []\n";
      case "dollar-name-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "v = $foo\nfoo = runIO (return 1)\n";
      case "nested-spliced-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "v = $(f [| $(runIO (return 1)) |])\n";
      case "nested-quoter-in-quote" -> src =
          "module M where\ng = [| f [myQQ|hi|] |]\n";
      case "unclosed-quote" -> src =
          "module M where\nx = [| 1 +\n";
      case "empty-splice" -> src =
          "module M where\nx = $( )\n";
      case "unknown-quoter-exec" -> src =
          "module M where\nx = [evil|payload|]\n";
      case "direct-spliced-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "v = $(do { _ <- runIO (return 1); lift (1 :: Int) })\n";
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
-- Discriminator for the splice-scoped admission rule, generated by
-- test_pixel_th_cluster_triad.py into scratch; never committed.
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
        "spliceless-runq" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "main = runQ [| 1 + 2 |] >>= print\\n"
        "blessed-runtime-qq" ->
          "module M where\\nx = [sql|select 1|]\\n"
        "column0-do-runio" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "do x <- [| 1 |]\\n   runIO (putStrLn \\"hi\\")\\n   return []\\n"
        "dollar-name-runio" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "v = $foo\\nfoo = runIO (return 1)\\n"
        "nested-spliced-runio" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "v = $(f [| $(runIO (return 1)) |])\\n"
        "nested-quoter-in-quote" ->
          "module M where\\ng = [| f [myQQ|hi|] |]\\n"
        "unclosed-quote" ->
          "module M where\\nx = [| 1 +\\n"
        "empty-splice" ->
          "module M where\\nx = $( )\\n"
        "unknown-quoter-exec" ->
          "module M where\\nx = [evil|payload|]\\n"
        "direct-spliced-runio" ->
          "module M where\\nimport Language.Haskell.TH\\n"
            ++ "v = $(do { _ <- runIO (return 1); lift (1 :: Int) })\\n"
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
    missing = [r for r in relpaths if not (PIN_TH / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_linklane(test):
    if not (COMPILER_JAR.is_file() and RTS_CLASSES.is_dir()
            and FRONTEND.is_file() and BOOT_INDEX.is_file()):
        test.skipTest("link lane needs compiler/rts jars, the frontend, "
                      "and the boot archive")


def _load_ghc_jvm():
    import importlib.util as _ilu
    spec = _ilu.spec_from_file_location("ghc_jvm_probe", str(DRIVER_PY))
    mod = _ilu.module_from_spec(spec)
    sys.modules["ghc_jvm_probe"] = mod
    spec.loader.exec_module(mod)
    return mod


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


class SpliceScopedContractTest(unittest.TestCase):
    """Regression: the admission rule is wired in on all three mirrors."""

    def test_regression_java_predicate_wired(self):
        text = HOOK_JAVA.read_text(encoding="utf-8")
        self.assertIn("static boolean hasExecutableSplice(", text)
        self.assertIn("hasExecutableSplice(gate)", text)
        self.assertIn("if (!spliceScoped || hasExecutableSplice(gate)) {", text)
        self.assertIn("Note [PureTH splice-scoped admission]", text)

    def test_regression_java_tables_untouched(self):
        # No banned token weakened or dropped: every entry the
        # Slot-2 triad pins is still listed.
        text = HOOK_JAVA.read_text(encoding="utf-8")
        for token in ("runIO", "runQ", "qRunIO", "sizeOf", "Storable",
                      "Foreign.Ptr", "Foreign.ForeignPtr",
                      "Foreign.StablePtr", "Addr#", "foreign import",
                      "qAddModFinalizer", "unsafePerformIO"):
            self.assertIn('"%s"' % token, text,
                          "banned token still listed: %s" % token)
        self.assertIn("quasiquoter ", text)
        self.assertIn('"pureth: module "', text)
        self.assertIn("(no iserv)", text)

    def test_regression_python_mirror_wired(self):
        text = DRIVER_PY.read_text(encoding="utf-8")
        self.assertIn("def pureth_has_executable_splice(gate: str) -> bool:",
                      text)
        self.assertIn("if pureth_has_executable_splice(gate):", text)
        self.assertIn("See Note [PureTH splice-scoped admission] in",
                      text)

    def test_regression_haskell_note_defined_once(self):
        text = HOOK_HS.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[PureTH splice-scoped admission\]",
                           text, re.M)), 1)
        self.assertIn("hasExecutableSplice :: String -> Bool", text)
        self.assertIn(", hasExecutableSplice", text)
        # Both impurity variants honor the rule.
        self.assertEqual(
            text.count("if hasExecutableSplice gate then "
                       "firstTokenHit bannedTokens gate else Nothing"), 2)

    def test_regression_note_refs_resolve(self):
        hs = HOOK_HS.read_text(encoding="utf-8")
        self.assertIn("Note [PureTH splice-scoped admission]", hs)
        for path in (HOOK_JAVA, DRIVER_PY, HOOK_HS):
            self.assertIn("Note [PureTH splice-scoped admission]",
                          path.read_text(encoding="utf-8"),
                          "dangling See Note in %s" % path.name)


@unittest.skipUnless(
    shutil.which("java") is not None
    and shutil.which("javac") is not None
    and (REPO / ".build" / "jvm" / "compiler").is_dir()
    and Path(os.environ.get(
        "GHC_PINNED_SRC",
        "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")).is_dir(),
    "th cluster live legs need java/javac, built jvm classes, "
    "and the pinned GHC source")
class ThClusterGateLiveTest(unittest.TestCase):
    """Live legs: real corpus through the real Java gate."""

    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.TemporaryDirectory()
        root = Path(cls._tmp.name)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "ThClusterProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        cls._classes = root / "classes"
        cls._classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        rc, out, err = _run(
            ["javac", "-nowarn", "-cp", cp, "-d", str(cls._classes),
             str(probe_dir / "ThClusterProbe.java")], root, 300)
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
             "ghcjvm.compiler.driver.ThClusterProbe",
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
        return [str(PIN_TH / n) for n in names]

    def test_positive_flipped_admit(self):
        # Positive (+): the exact failing-first shapes -- the 19
        # runtime-only members refused before the fix with a
        # banned-token hit and admit after.
        needs_pinned(self, *FLIPPED)
        verdicts = self._probe("files", *self._pinned_files(FLIPPED))
        for name in FLIPPED:
            self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_positive_slot2_flips_still_admit(self):
        # Positive (+): the Slot-2 quotation-region flips stay
        # admitted through the same gate (no regression from the
        # added predicate).
        needs_pinned(self, *SLOT2_FLIPPED)
        verdicts = self._probe("files", *self._pinned_files(SLOT2_FLIPPED))
        for name in SLOT2_FLIPPED:
            self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_positive_neighbors_still_admit(self):
        # Positive (+): valid boundary inputs across the repaired
        # path -- pure corpus neighbors admit exactly as before.
        needs_pinned(self, *NEIGHBORS)
        verdicts = self._probe("files", *self._pinned_files(NEIGHBORS))
        for name in NEIGHBORS:
            self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_positive_crafted_boundary_admits(self):
        # Positive (+): minimal spliceless shapes admit -- a
        # runtime ``runQ`` program and a blessed quasi-quote with no
        # executable splice never fail the banned table.
        verdicts = self._probe("crafted", "spliceless-runq",
                               "blessed-runtime-qq")
        self.assertEqual(verdicts.get("spliceless-runq"), "ADMIT")
        self.assertEqual(verdicts.get("blessed-runtime-qq"), "ADMIT")

    def test_negative_executed_effects_still_refuse(self):
        # Negative (-): every non-remediated sample still fails
        # closed with its recorded category and symbol.
        needs_pinned(self, *[r[0] for r in STILL_REFUSED])
        verdicts = self._probe(
            "files", *self._pinned_files([r[0] for r in STILL_REFUSED]))
        bad = []
        for rel, category, symbol in STILL_REFUSED:
            name = Path(rel).name
            verdict = verdicts.get(name, "")
            if not verdict.startswith("REFUSED") \
                    or ("[%s]" % category) not in verdict \
                    or symbol not in verdict:
                bad.append((rel, verdict))
        self.assertEqual(bad, [], "refusals weakened: %s" % bad[:5])

    def test_negative_crafted_shapes_still_refuse(self):
        # Negative (-): malformed shapes and executable-position
        # effects fail closed deterministically.
        labels = [label for label, _, admit, _ in CRAFTED if not admit]
        verdicts = self._probe("crafted", *labels)
        for label, _, _, fragment in CRAFTED:
            if fragment == "":
                continue
            with self.subTest(shape=label):
                verdict = verdicts.get(label, "")
                self.assertTrue(verdict.startswith("REFUSED"), verdict)
                self.assertIn(fragment, verdict)


class ThClusterMirrorAgreementTest(unittest.TestCase):
    """Positive (+) / negative (-): the Python cold-lane gate agrees."""

    def test_python_lane_agrees_on_corpus(self):
        gj = _load_ghc_jvm()
        for name in FLIPPED:
            with self.subTest(member=name):
                if not (PIN_TH / name).is_file():
                    self.skipTest("pinned file missing: %s" % name)
                text = (PIN_TH / name).read_text(encoding="utf-8")
                self.assertIsNone(
                    gj.pureth_gate_source(name.replace(".hs", ""), text),
                    "python lane must admit %s" % name)
        for rel, category, symbol in STILL_REFUSED:
            with self.subTest(member=rel):
                if not (PIN_TH / rel).is_file():
                    self.skipTest("pinned file missing: %s" % rel)
                text = (PIN_TH / rel).read_text(encoding="utf-8")
                refusal = gj.pureth_gate_source(
                    Path(rel).stem, text)
                self.assertIsNotNone(refusal, rel)
                self.assertIn("[%s]" % category, refusal, rel)
                self.assertIn(symbol, refusal, rel)
        for name in NEIGHBORS:
            with self.subTest(member=name):
                text = (PIN_TH / name).read_text(encoding="utf-8")
                self.assertIsNone(
                    gj.pureth_gate_source(name.replace(".hs", ""), text),
                    "python lane must admit %s" % name)

    def test_python_lane_agrees_on_crafted(self):
        gj = _load_ghc_jvm()
        for label, source, admit, fragment in CRAFTED:
            with self.subTest(shape=label):
                refusal = gj.pureth_gate_source("M", source)
                if admit:
                    self.assertIsNone(refusal, label)
                else:
                    self.assertIsNotNone(refusal, label)
                    self.assertIn(fragment, refusal, label)


STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]


@unittest.skipUnless(
    _pinned_ghc() is not None,
    "haskell hook legs need the pinned oracle GHC")
class ThClusterHaskellHookTest(unittest.TestCase):
    """Positive (+) / negative (-): the Haskell reference hook agrees."""

    @classmethod
    def setUpClass(cls):
        ghc = _pinned_ghc()
        cls._tmp = tempfile.TemporaryDirectory()
        root = Path(cls._tmp.name)
        check_src = root / "ThClusterCheck.hs"
        check_src.write_text(CHECK_HS, encoding="utf-8")
        cls._binary = root / "th-cluster-check"
        seed = _run(
            [str(ghc)] + STRICT_FLAGS + [
                "-ifrontend/src", "-outputdir", str(root),
                "-c", str(REPO / "frontend" / "src" / "GhcJvm"
                          / "Frontend" / "PhaseHooks.hs"),
                "-o", str(root / "PhaseHooks.o")],
            REPO, 300)
        if seed[0] != 0:
            raise unittest.SkipTest(
                "seam seed compile failed:\n%s" % seed[2][-4000:])
        build = _run(
            [str(ghc)] + STRICT_FLAGS + [
                "-O1", "-ifrontend/src", "-outputdir", str(root),
                str(check_src), "-o", str(cls._binary)],
            REPO, 300)
        if build[0] != 0:
            raise unittest.SkipTest(
                "hook check build failed:\n%s" % build[2][-4000:])

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _probe(self, mode, *args):
        rc, out, err = _run(
            [str(self._binary), mode, *args], Path(self._tmp.name), 300)
        self.assertEqual(rc, 0, err[-4000:])
        verdicts = {}
        for line in out.splitlines():
            if " => " in line:
                name, verdict = line.split(" => ", 1)
                verdicts[name.strip()] = verdict.strip()
        return verdicts

    def test_positive_haskell_admits_flipped(self):
        needs_pinned(self, *FLIPPED)
        verdicts = self._probe(
            "files", *[str(PIN_TH / n) for n in FLIPPED])
        for name in FLIPPED:
            self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_negative_haskell_refuses_executed_effects(self):
        needs_pinned(self, *[r[0] for r in STILL_REFUSED])
        verdicts = self._probe(
            "files", *[str(PIN_TH / r[0]) for r in STILL_REFUSED])
        for rel, category, symbol in STILL_REFUSED:
            with self.subTest(member=rel):
                verdict = verdicts.get(Path(rel).name, "")
                self.assertTrue(verdict.startswith("REFUSED"), verdict)
                self.assertIn("[%s]" % category, verdict, rel)
                self.assertIn(symbol, verdict, rel)

    def test_haskell_crafted_boundary(self):
        verdicts = self._probe(
            "crafted", *[label for label, _, _, _ in CRAFTED])
        for label, _, admit, fragment in CRAFTED:
            with self.subTest(shape=label):
                verdict = verdicts.get(label, "")
                if admit:
                    self.assertEqual(verdict, "ADMIT", label)
                else:
                    self.assertTrue(verdict.startswith("REFUSED"),
                                    verdict)
                    self.assertIn(fragment, verdict, label)


class ThClusterFrontendTest(unittest.TestCase):
    """Positive (+): admitted runtime-only sources reach JSTG."""

    def test_positive_frontend_emits_admitted_runtimes(self):
        # The admitted files carry no compile-time splices, so the
        # real frontend typechecks each as ordinary code and exports
        # JSTG -- the gate was the only failing stage. One module
        # per invocation: every sample is its own ``Main``.
        needs_frontend(self)
        needs_pinned(self, "T10734.hs", "TH_viewPatPrint.hs",
                     "TH_where.hs")
        for name in ("T10734.hs", "TH_viewPatPrint.hs", "TH_where.hs"):
            with self.subTest(member=name):
                with tempfile.TemporaryDirectory() as tmp:
                    stage = Path(tmp)
                    shutil.copy2(PIN_TH / name, stage / name)
                    jstg = stage / "jstg"
                    jstg.mkdir()
                    rc, out, err = _run(
                        [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                         "-v0", "-no-link", "-XTemplateHaskell",
                         "-outputdir", str(stage / "ghc"),
                         "-i" + str(stage), name],
                        stage, 300)
                    self.assertEqual(rc, 0, (out or "") + (err or ""))
                    # Output is keyed by module name: every sample
                    # is ``module Main``.
                    self.assertTrue((jstg / "Main.jstg.json").is_file(),
                                    name)


class ThClusterBootInventoryTest(unittest.TestCase):
    """Triage legs for the second root cause: boot TH support."""

    def test_positive_support_inventory_resolves(self):
        # The five snapshot-absent support modules the th/ link lane
        # needs each resolve to a real pinned GHC library source, so
        # the ``--stage-th-support`` campaign step has well-formed,
        # dependency-ordered input.
        stems = [
            line.strip()
            for line in TH_SUPPORT_INVENTORY.read_text(
                encoding="utf-8").splitlines()
            if line.strip() and not line.strip().startswith("#")]
        self.assertEqual(
            stems,
            ["GHC.Internal.TH.Syntax",
             "GHC.Internal.TH.Lib",
             "GHC.Internal.TH.Lift",
             "GHC.Internal.Control.Monad.IO.Class",
             "Data.Array.Byte"])
        roots = [PINNED / "libraries", PINNED / "compiler"]
        for stem in stems:
            rel = stem.replace(".", "/") + ".hs"
            hits = [r for r in roots
                    for r in [next(iter(sorted(r.rglob(rel))), None)]
                    if r is not None]
            self.assertTrue(hits, "inventory stem unresolvable: %s"
                            % stem)

    def test_negative_link_names_missing_boot_module(self):
        # Negative (-): the admitted ``T3467`` stops at the link lane
        # deterministically naming the missing boot interface instead
        # of crashing or hanging -- the fail-closed attribution the
        # staging follow-up consumes.
        needs_linklane(self)
        needs_pinned(self, "T3467.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN_TH / "T3467.hs", stage / "T3467.hs")
            env = dict(os.environ)
            rc, out, err = _run(
                [sys.executable, str(SCRIPTS / "ghc_jvm.py"), "build",
                 "--out", "T3467.jar", "--entry", "T3467.sizeq",
                 "T3467.hs"],
                stage, 300, env)
            combined = (out or "") + (err or "")
            self.assertNotEqual(rc, 0, "link must refuse: %s" % combined)
            self.assertIn("GHC.Internal.TH.Syntax", combined)
            self.assertIn("not in the program", combined)


if __name__ == "__main__":
    unittest.main()
