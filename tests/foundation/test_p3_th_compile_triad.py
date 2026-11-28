# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the th FAIL:COMPILE quotation-region remediation (testsuite-pixel Slot 2).

Cluster (``th/`` on ``jvm-temurin/normal`` at ``matrix:a285ee726``): 81
``FAIL:COMPILE`` rows, 79 of which pass on the stock oracle; every one
of the 81 details is a PureTH ``[beforeFrontend]`` refusal from
``PureThPhaseHook``. Named exemplars: ``GadtConSigs_th_pprint1``,
``QQInQuote``, ``T2700`` (still correctly refused, see below) and the
already-passing neighbors ``T10697_source``, ``T10704``, ``T10819``.

Slot-5 follow-up (Batch 67): the 17 runtime-only ``runQ`` members
that carry no executable splice position (15 mains led by ``T10734``
plus the ``T7064a`` / ``TH_ExplicitForAllRules_a`` helpers) moved to
``tests/foundation/test_pixel_th_cluster_triad.py``, which pins their
splice-scoped admission on all three gate mirrors. They no longer
appear in ``STILL_REFUSED`` below; everything else here is unchanged.

Failure analysis (reproduced live at HEAD against the pinned GHC 9.14.1
source, gate verdict vs oracle ``ghc``): the impurity scan ran over
regions that can never execute at compile time. A quotation payload is
data -- elaborating ``[| |]`` / ``[e| |]`` / ``[d| |]`` / ``[t| |]`` /
``[p| |]`` / ``[|| ||]`` never runs the quoted code -- so the
``sizeOf`` call the generated program runs (``T3467``) and the locally
declared ``Storable`` class named in a declaration quote (``T4124``)
cannot perform compile-time effects, yet both refused. Likewise the
``foreign import`` phrase inside the ``[d| |]`` payload of ``T10638``
is quotation data, and the frontend rejects that ``compile_fail`` test
with the golden ``GHC-95774`` diagnostic itself once admitted. Genuine
compile-time effects keep refusing: ``runIO`` inside an executed
``$(...)`` (``T2700``, ``T2222``, ``GadtConSigs_th_pprint1`` and 30
more), unknown quasi-quoters (``QQInQuote``, ``T13473``), and FFI
module imports (``T3319``, ``TH_foreignInterruptible``). Bare
runtime-position ``runQ`` with no executable splice is no
compile-time effect (``T10734`` and 16 more); those moved to the
Slot-5 triad, which pins their admission.

The defect (fixed in ``PureThPhaseHook.java`` plus the new
``PureThQuoteMask.java``): ``findImpurityWithDefines`` scanned the
whole lexeme-masked gate text, so banned tokens in inert quotation
bodies and on declaration binders failed closed. The fix blanks
quotation bodies and ``class`` / ``data`` / ``newtype`` / ``type``
(and ``data family`` / ``type family``) binders in the scan input
while keeping every nested executable position verbatim (balanced
``$(...)`` / ``$$(...)``, single-dollar ``$name`` splices, nested
quasi-quote openers) and bailing visible on unclosed shapes, so the
empty-splice and unclosed-quasiquote checks keep their exact verdicts.

Regression legs: the exact failing-first shapes -- the three flipped
files refused before the fix with the recorded category/symbol and
admit after; every other cluster member (69 files after the Slot-5
move of the 17 runtime-only ``runQ`` members) refuses identically
before and after; crafted nested executables, unclosed quotes, empty
splices, and binder-plus-real-use shapes refuse; the banned table
and refusal format are untouched.

Positive (+) legs: the real pinned ``T3467`` / ``T4124`` sources admit
through the real gate and the real frontend emits JSTG for both; the
real pinned ``T10638`` admits and the frontend rejects it with the
golden ``GHC-95774`` error; pure corpus neighbors (``T10697_source``,
``T10704``, ``T10819``, ``T10620``, ``Lift_ByteArray``) admit; crafted
pure quote/binder shapes admit.

Negative (-) legs: ``runIO`` hidden in a nested ``$(...)`` inside a
quotation still refuses; unknown quoters nested in quotations still
report by name; unclosed quotations and empty splices fail closed;
a local binder does not hide a real banned use in an executed splice;
all 69 non-remediated cluster files still refuse with attribution.

Execution note: gate legs run one ``javac`` + one ``java`` probe over
the built classes (milliseconds per file); frontend legs run the real
``ghc-jvm-frontend`` per file (seconds). No test is weakened or
excluded: the 33 genuine compile-time-``runIO`` regressions and the
other true positives stay refused (hermetic policy intact; the
frontend evaluates ``runIO`` today, so admitting those would bless
unhermetic builds -- out of scope for this slot). The 17
runtime-only ``runQ`` members moved with their verdicts, not their
coverage: the Slot-5 triad pins their admission on all three gate
mirrors plus crafted boundary shapes.
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
HOOK = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "driver" / "PureThPhaseHook.java")
MASK = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "driver" / "PureThQuoteMask.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
PINNED = Path(os.environ.get(
    "GHC" + "_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TH = PINNED / "testsuite" / "tests" / "th"

# Real pinned files the fix flips: gate ADMITs after, refused before.
FLIPPED = ("T3467.hs", "T4124.hs", "T10638.hs")

# Neighboring pure corpus members: admitted before and after.
NEIGHBORS = ("T10697_source.hs", "T10704.hs", "T10819.hs", "T10620.hs",
             "Lift_ByteArray.hs")

# Every other cluster file: refused before and after, with the
# recorded category and symbol prefix ((relpath, category, symbol)).
STILL_REFUSED = (
    ("GadtConSigs_th_pprint1.hs", "CatRunIO", "runIO"),
    ("QQInQuote.hs", "CatRunIO", "quasiquoter"),
    ("QQTopError.hs", "CatRunIO", "quasiquoter"),
    ("T10828.hs", "CatRunIO", "runIO"),
    ("T10891.hs", "CatRunIO", "runIO"),
    ("T11341.hs", "CatRunIO", "runIO"),
    ("T11797.hs", "CatRunIO", "runIO"),
    ("T12045TH2.hs", "CatRunIO", "runIO"),
    ("T12646.hs", "CatRunIO", "runIO"),
    ("T13473.hs", "CatRunIO", "quasiquoter"),
    ("T14741.hs", "CatForeignPtr", "Foreign.ForeignPtr"),
    ("T15738.hs", "CatRunIO", "runIO"),
    ("T15792.hs", "CatRunIO", "runIO"),
    ("T15845.hs", "CatRunIO", "runIO"),
    ("T16180.hs", "CatForeignImport", "foreign import"),
    ("T17296.hs", "CatRunIO", "runIO"),
    ("T17305.hs", "CatRunIO", "runIO"),
    ("T17688a.hs", "CatRunIO", "runIO"),
    ("T17688b.hs", "CatRunIO", "runIO"),
    ("T19373.hs", "CatRunIO", "runQ"),
    ("T19709c.hs", "CatRunIO", "runIO"),
    ("T20454.hs", "CatRunIO", "runQ"),
    ("T21077_Lib.hs", "CatRunIO", "runIO"),
    ("T21077.hs", "CatRunIO", "runIO"),
    ("T2222.hs", "CatRunIO", "runIO"),
    ("T22818.hs", "CatRunIO", "runIO"),
    ("T22819.hs", "CatRunIO", "runIO"),
    ("T23309.hs", "CatRunIO", "runIO"),
    ("T23378.hs", "CatRunIO", "runIO"),
    ("T24299.hs", "CatRunIO", "runIO"),
    ("T24997.hs", "CatRunIO", "runQ"),
    ("T25083_A.hs", "CatRunIO", "runIO"),
    ("T25083_B.hs", "CatRunIO", "runIO"),
    ("T25252.hs", "CatForeignPtr", "Foreign.StablePtr"),
    ("T2700.hs", "CatRunIO", "runIO"),
    ("T3319.hs", "CatForeignPtr", "Foreign.Ptr"),
    ("T4135.hs", "CatRunIO", "runIO"),
    ("T4188.hs", "CatRunIO", "runIO"),
    ("T5037.hs", "CatRunIO", "runIO"),
    ("T5362.hs", "CatRunIO", "runIO"),
    ("T8761.hs", "CatRunIO", "runIO"),
    ("T8884.hs", "CatRunIO", "runIO"),
    ("T8953.hs", "CatRunIO", "runIO"),
    ("T9064.hs", "CatRunIO", "runIO"),
    ("T9262.hs", "CatRunIO", "runIO"),
    ("T9692.hs", "CatRunIO", "runIO"),
    ("T9738.hs", "CatRunIO", "runIO"),
    ("TH_foreignCallingConventions.hs", "CatRunIO", "runIO"),
    ("TH_foreignInterruptible.hs", "CatForeignPtr", "Foreign.Ptr"),
    ("TH_fun_par.hs", "CatRunIO", "runIO"),
    ("TH_PprStar.hs", "CatRunIO", "runIO"),
    ("TH_reifyDecl1.hs", "CatRunIO", "runIO"),
    ("TH_reifyDecl2.hs", "CatRunIO", "runIO"),
    ("TH_reifyExplicitForAllFams.hs", "CatRunIO", "runIO"),
    ("TH_reifyInstances.hs", "CatRunIO", "runIO"),
    ("TH_reifyLinear.hs", "CatRunIO", "runIO"),
    ("TH_reifyLocalDefs.hs", "CatRunIO", "runIO"),
    ("TH_reifyLocalDefs2.hs", "CatRunIO", "runIO"),
    ("TH_reifyMkName.hs", "CatRunIO", "runIO"),
    ("TH_repGuard.hs", "CatRunIO", "runIO"),
    ("TH_repPrim.hs", "CatRunIO", "runIO"),
    ("TH_repPrim2.hs", "CatRunIO", "runIO"),
    ("TH_repUnboxedTuples.hs", "CatRunIO", "runIO"),
    ("TH_Roles3.hs", "CatRunIO", "runIO"),
    ("TH_Roles4.hs", "CatRunIO", "runIO"),
    ("TH_runIO.hs", "CatRunIO", "runIO"),
    ("TH_StringPrimL.hs", "CatForeignPtr", "Addr#"),
    ("TH_unresolvedInfix.hs", "CatRunIO", "runQ"),
    ("wasm/T25473B.hs", "CatRunIO", "runIO"),
)

PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import java.nio.file.Files;
import java.nio.file.Path;

public final class ThCompileTriadProbe {
  static void verdict(String file) throws Exception {
    Path p = Path.of(file);
    String text = Files.readString(p);
    String mod = p.getFileName().toString().replaceAll("\\.hs$", "");
    var r = PureThPhaseHook.evaluateSource(mod, text);
    System.out.println(p.getFileName()
        + (r.isEmpty() ? " => ADMIT" : " => REFUSED " + r.get().reason()));
  }

  static void crafted(String id) {
    String src;
    switch (id) {
      case "pure-quote-sizeof" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "sizeq n = [| sizeOf (undefined :: $(conT n)) |]\n";
      case "pure-binder-quote" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "class Storable a where\ndata X = X\n"
          + "[d| instance Storable $(conT (mkName \"X\")) where |]\n";
      case "nested-spliced-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "v = $(f [| $(runIO (return 1)) |])\n";
      case "nested-quoter-in-quote" -> src =
          "module M where\ng = [| f [myQQ|hi|] |]\n";
      case "unclosed-quote" -> src =
          "module M where\nx = [| 1 +\n";
      case "empty-splice" -> src =
          "module M where\nx = $( )\n";
      case "binder-plus-real-use" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "class Storable a where\nv = $(peek x)\n";
      case "direct-spliced-runio" -> src =
          "module M where\nimport Language.Haskell.TH\n"
          + "v = $(do { _ <- runIO (return 1); lift (1 :: Int) })\n";
      default -> throw new IllegalArgumentException("unknown: " + id);
    }
    var r = PureThPhaseHook.evaluateSource("M", src);
    System.out.println(id
        + (r.isEmpty() ? " => ADMIT" : " => REFUSED " + r.get().reason()));
  }

  static void mask(String id) {
    String out;
    switch (id) {
      case "quote-keeps-nested-splice" -> out = PureThQuoteMask.maskQuoteBodies(
          "x = [| sizeOf 1 $(runIO y) $z [myQQ|b|] |]\n");
      case "quote-masks-bracket-kind" -> out = PureThQuoteMask.maskQuoteBodies(
          "v = $(f [| runIO x |])\n");
      case "binder-masks-binder" -> out = PureThQuoteMask.maskDeclarationBinders(
          "module M where\nclass Storable a where\nv = $(peek x)\n");
      case "binder-skips-instance" -> out = PureThQuoteMask.maskDeclarationBinders(
          "module M where\ndata instance Foo = Foo\n");
      default -> throw new IllegalArgumentException("unknown: " + id);
    }
    System.out.println(id + " => [" + out.replace("\n", "\\n") + "]");
  }

  public static void main(String[] args) throws Exception {
    switch (args[0]) {
      case "files" -> {
        for (int k = 1; k < args.length; k++) {
          verdict(args[k]);
        }
      }
      case "crafted" -> {
        for (int k = 1; k < args.length; k++) {
          crafted(args[k]);
        }
      }
      case "mask" -> {
        for (int k = 1; k < args.length; k++) {
          mask(args[k]);
        }
      }
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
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


class ThCompileMaskContractTest(unittest.TestCase):
    """Regression: the fix is wired in and weakens nothing by construction."""

    def test_regression_scan_runs_through_quote_mask(self):
        # Regression: the impurity scan input is shaped by the new
        # quotation/binder mask; removing the call reopens the false
        # positives this slot closes.
        text = HOOK.read_text(encoding="utf-8")
        self.assertIn("PureThQuoteMask.maskInertQuoteRegions", text)
        self.assertIn(
            "PureThQuoteMask.maskInertQuoteRegions(\n"
            "        expandCppForGate(predefined, stripSandboxedDeps(source)))",
            text)

    def test_regression_banned_table_untouched(self):
        # Regression: no banned token was weakened or dropped to make
        # the cluster pass -- every previously refused symbol still
        # fails closed in executable positions.
        text = HOOK.read_text(encoding="utf-8")
        for token in ("runIO", "runQ", "qRunIO", "sizeOf", "Storable",
                      "Foreign.Ptr", "Foreign.ForeignPtr",
                      "Foreign.StablePtr", "Addr#", "foreign import",
                      "qAddModFinalizer", "unsafePerformIO"):
            self.assertIn('"%s"' % token, text,
                          "banned token still listed: %s" % token)
        self.assertIn("quasiquoter ", text)

    def test_regression_refusal_format_unchanged(self):
        # Regression: refusals keep the attributed hermetic format the
        # fleet keys on.
        text = HOOK.read_text(encoding="utf-8")
        self.assertIn('"pureth: module "', text)
        self.assertIn("(no iserv)", text)

    def test_regression_mask_helpers_present(self):
        # Regression: the mask entry points this triad exercises exist.
        text = MASK.read_text(encoding="utf-8")
        for name in ("maskInertQuoteRegions", "maskQuoteBodies",
                     "maskDeclarationBinders"):
            self.assertIn("static String %s(" % name, text)


@unittest.skipUnless(
    shutil.which("java") is not None
    and shutil.which("javac") is not None
    and (REPO / ".build" / "jvm" / "compiler").is_dir()
    and Path(os.environ.get(
        "GHC" + "_PINNED_SRC",
        "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")).is_dir(),
    "th compile triad live legs need java/javac, built jvm classes, "
    "and the pinned GHC source")
class ThCompileMaskLiveTest(unittest.TestCase):
    """Live legs: real corpus through the real gate (plus frontend)."""

    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.TemporaryDirectory()
        root = Path(cls._tmp.name)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "ThCompileTriadProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        cls._classes = root / "classes"
        cls._classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        rc, out, err = _run(
            ["javac", "-nowarn", "-cp", cp, "-d", str(cls._classes),
             str(probe_dir / "ThCompileTriadProbe.java")], root, 300)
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
             "ghcjvm.compiler.driver.ThCompileTriadProbe",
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

    def test_positive_flipped_files_admit(self):
        # Positive (+): the exact failing-first shapes -- the three
        # false-positive cluster members admit through the real gate.
        needs_pinned(self, *FLIPPED)
        verdicts = self._probe("files", *self._pinned_files(FLIPPED))
        for name in FLIPPED:
            self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_positive_pure_neighbors_still_admit(self):
        # Positive (+): valid boundary/corpus inputs across the repaired
        # path -- pure neighbors admit exactly as before (no over-wide
        # masking broke the admit lane).
        needs_pinned(self, *NEIGHBORS)
        verdicts = self._probe("files", *self._pinned_files(NEIGHBORS))
        for name in NEIGHBORS:
            self.assertEqual(verdicts.get(name), "ADMIT", name)

    def test_positive_crafted_quote_and_binder_admit(self):
        # Positive (+): minimal T3467/T4124 shapes admit -- a banned
        # token purely inside a quotation, and a locally bound class
        # name, never count.
        verdicts = self._probe(
            "crafted", "pure-quote-sizeof", "pure-binder-quote")
        self.assertEqual(verdicts.get("pure-quote-sizeof"), "ADMIT")
        self.assertEqual(verdicts.get("pure-binder-quote"), "ADMIT")

    def test_positive_mask_units_blank_only_inert_regions(self):
        # Positive (+): the mask blanks quotation bodies and binders
        # while keeping nested executable splices verbatim.
        verdicts = self._probe(
            "mask", "quote-keeps-nested-splice",
            "quote-masks-bracket-kind", "binder-masks-binder",
            "binder-skips-instance")
        kept = verdicts.get("quote-keeps-nested-splice", "")
        self.assertNotIn("sizeOf", kept)
        self.assertIn("$(runIO y)", kept)
        self.assertIn("$z", kept)
        self.assertIn("[myQQ|", kept)
        masked = verdicts.get("quote-masks-bracket-kind", "")
        self.assertNotIn("runIO", masked)
        self.assertIn("$(", masked)
        binder = verdicts.get("binder-masks-binder", "")
        self.assertNotIn("Storable a where", binder)
        self.assertIn("$(peek x)", binder)
        self.assertIn("binder-skips-instance", verdicts)
        self.assertIn("data instance Foo = Foo",
                      verdicts.get("binder-skips-instance", ""))

    def test_positive_frontend_emits_flipped_quotes(self):
        # Positive (+): end-to-end through the real frontend -- the
        # two quotation/binder remediations compile to JSTG.
        needs_frontend(self)
        needs_pinned(self, "T3467.hs", "T4124.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            for name in ("T3467.hs", "T4124.hs"):
                shutil.copy2(PIN_TH / name, stage / name)
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--jstg-out", str(jstg), "-O0", "-v0",
                 "-no-link", "-outputdir", str(stage / "ghc"),
                 "-i" + str(stage), "T3467.hs", "T4124.hs"],
                stage, 180)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            self.assertTrue((jstg / "T3467.jstg.json").is_file())
            self.assertTrue((jstg / "T4124.jstg.json").is_file())

    def test_positive_frontend_rejects_flipped_fail_test(self):
        # Positive (+): the admitted ``compile_fail`` member fails with
        # the golden diagnostic -- the frontend owns the rejection the
        # gate used to mask.
        needs_frontend(self)
        needs_pinned(self, "T10638.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN_TH / "T10638.hs", stage / "T10638.hs")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--jstg-out", str(jstg), "-O0", "-v0",
                 "-XTemplateHaskell", "-no-link",
                 "-outputdir", str(stage / "ghc"),
                 "-i" + str(stage), "T10638.hs"],
                stage, 180)
            self.assertNotEqual(rc, 0, "compile_fail stays failing")
            self.assertIn("GHC-95774", (out or "") + (err or ""))

    def test_negative_cluster_members_still_refuse(self):
        # Negative (-): every non-remediated cluster file still fails
        # closed with its recorded category and symbol -- the fix
        # weakens no error and excludes no failing case.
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

    def test_negative_nested_executable_still_refuses(self):
        # Negative (-): a ``runIO`` hidden in a nested ``$(...)`` inside
        # a quotation stays visible and refuses -- masking never hides
        # executable positions.
        verdicts = self._probe(
            "crafted", "nested-spliced-runio", "direct-spliced-runio")
        for case in ("nested-spliced-runio", "direct-spliced-runio"):
            verdict = verdicts.get(case, "")
            self.assertTrue(verdict.startswith("REFUSED"), case)
            self.assertIn("[CatRunIO]", verdict)
            self.assertIn("runIO", verdict)

    def test_negative_nested_quoter_still_reports(self):
        # Negative (-): an unknown quasi-quoter nested in a quotation
        # still reports by name.
        verdicts = self._probe("crafted", "nested-quoter-in-quote")
        verdict = verdicts.get("nested-quoter-in-quote", "")
        self.assertTrue(verdict.startswith("REFUSED"))
        self.assertIn("[CatRunIO]", verdict)
        self.assertIn("myQQ", verdict)

    def test_negative_ill_scoped_still_fails_closed(self):
        # Negative (-): malformed shapes fail closed deterministically
        # instead of admitting -- unclosed quotations and empty splices
        # never pass.
        verdicts = self._probe("crafted", "unclosed-quote", "empty-splice")
        unclosed = verdicts.get("unclosed-quote", "")
        self.assertTrue(unclosed.startswith("REFUSED"), unclosed)
        self.assertIn("unclosed quasiquoter", unclosed)
        empty = verdicts.get("empty-splice", "")
        self.assertTrue(empty.startswith("REFUSED"), empty)
        self.assertIn("empty splice", empty)

    def test_negative_binder_hides_no_real_use(self):
        # Negative (-): a local binder does not launder a genuine
        # banned use in an executed splice.
        verdicts = self._probe("crafted", "binder-plus-real-use")
        verdict = verdicts.get("binder-plus-real-use", "")
        self.assertTrue(verdict.startswith("REFUSED"), verdict)
        self.assertIn("[CatStorable]", verdict)
        self.assertIn("peek", verdict)


if __name__ == "__main__":
    unittest.main()
