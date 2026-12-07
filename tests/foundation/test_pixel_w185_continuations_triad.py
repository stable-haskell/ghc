# SPDX-License-Identifier: Apache-2.0
"""Pixel W185 JVM RTS continuations triad: missing-prompt raise + tag/underflow.

Pixel ``rts/continuations`` (``cont_missing_prompt_err`` plus prompt tag
equality and stack capture underflow), owned paths only:
``jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/PromptTagFamily.java``,
``jvm/rts/src/ghcjvm/rts/PromptFrame.java``,
``jvm/rts/src/ghcjvm/rts/PromptTagOps.java``.

Upstream oracle (pinned GHC 9.14 ``testsuite/tests/rts/continuations``):
``cont_missing_prompt_err`` runs ``prompt tag1 $ control0 tag2 ...`` and
must die with exit 1 and the exact stderr
``cont_missing_prompt_err: Uncaught exception ghc-internal:GHC.Internal.
Control.Exception.Base.NoMatchingContinuationPrompt:\\n\\nGHC.Internal.Exts.
control0#: no matching prompt in the current continuation\\n``. Natively
``stg_control0zh_ll`` jumps to ``stg_raisezh(noMatchingContinuationPrompt)``
when the capture finds no prompt (see Note [When capturing the continuation
fails] in ``rts/Continuation.c``): a catchable Haskell exception, not a
fault. The ``cont_simple_shift`` / ``cont_exn_masking`` / ``T23513`` rows
define the round-trip side: same-tag capture, masking-state capture, and
nested prompts keep identity and masking.

Pre-fix defect: ``ContinuationOps.control0`` reports every capture
rejection as a fault (``control0 capture rejected: ...``, exit 4,
invisible to ``catch#``), and ``ContinuationFamily`` emitted that engine
directly. A missing prompt (empty stack, or a ``STOP`` bottom / wrong tag
scanned past its delimiter / update/STM barrier above the prompt) faulted
instead of raising.

Fix (owned paths only): ``PromptTagOps.control0`` delegates to the
canonical engine and converts exactly the two no-prompt-matched faults
(``no matching prompt``, ``capture barrier before matching prompt``)
into the GHC ``NoMatchingContinuationPrompt`` raise (see Note
[Missing-prompt raise for control0#]); ``ContinuationFamily`` emits the
new entry with an unchanged descriptor. ``PromptTagFamily`` and
``PromptFrame`` are audited unchanged: prompt install/unwind keep their
exact frame shape and delimiter semantics.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the pre-fix synthesis (``PromptTagOps.control0`` reduced to
  the engine-direct call; ``ContinuationFamily`` repointed at
  ``ContinuationOps``) fails the fix predicates, and the pre-fix overlay
  goes red at runtime (missing prompt faults with the engine text and no
  raise) while the fixed tree is green.
* positive (+): the fixed tree raises (RAISE, USER payload, byte-identical
  ``TopHandler`` rendering, ``isUncaughtHaskell``), distinct tags never
  match, same-tag capture round-trips through ``Dispatcher`` (handler
  observes the ``Pap`` continuation, prompt body aborted, DONE), a
  ``catch#`` above observes the raise, segmented stacks neither misfire
  nor crash, and the Note/See discipline plus the emission targets hold.
* negative (-): corrupt/contract-violating inputs still fail closed
  deterministically with no raise and no crash: a non-applicable handler,
  a null tag, and a dangling word payload keep their exact engine faults,
  and the engine-direct fault compositions stay pinned so any engine
  recomposition fails loudly instead of silently restoring the fault.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/PromptTagOps.java"
FAMILY_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java"
PROMPT_FAMILY_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/PromptTagFamily.java"
FRAME_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/PromptFrame.java"

NOTE_TITLE = "Missing-prompt raise for control0#"

# Pinned GHC 9.14 oracle text (testsuite/tests/rts/continuations/
# cont_missing_prompt_err.stderr): type line + message.
ORACLE_TYPE = (
    "ghc-internal:GHC.Internal.Control.Exception.Base"
    ".NoMatchingContinuationPrompt:"
)
ORACLE_MESSAGE = (
    "GHC.Internal.Exts.control0#: no matching prompt "
    "in the current continuation"
)

ENGINE_MISSING = "control0 capture rejected: no matching prompt"
ENGINE_BARRIER = "control0 capture rejected: capture barrier before matching prompt"
ENGINE_BAD_HANDLER = "control0 requires an applicable handler"
ENGINE_BAD_TAG = "control0 capture rejected: invalid tag or masking state"
ENGINE_DANGLING = "control0 capture rejected: dangling stack word payload"


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    import sys

    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_home() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env:
        home = Path(env)
        if (home / "bin" / "java").is_file():
            return home
    which = shutil.which("java")
    if which:
        return Path(which).resolve().parents[1]
    return None


def _javac() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env and (Path(env) / "bin" / "javac").is_file():
        return Path(env) / "bin" / "javac"
    which = shutil.which("javac")
    return Path(which) if which else None


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()
RTS = BUILD_ROOT / "jvm" / "rts"

DRIVER_MAIN = "W185ContinuationsDriver"

DRIVER_SRC = r"""
import ghcjvm.rts.Abi;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.ContinuationOps;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Pap;
import ghcjvm.rts.PromptTag;
import ghcjvm.rts.PromptTagOps;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TopHandler;

public final class W185ContinuationsDriver {
  private W185ContinuationsDriver() {}

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      throw new AssertionError(leg);
    }
    System.out.println("ok " + leg);
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final class Ret extends Code {
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w185-ret", 0, 0, 1, 0, 0);
    int calls;
    @Override public int run(int label, Fiber f) {
      calls++;
      f.r[0] = "w185-value";
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class Handler extends Code {
    final Object result = new Object();
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w185-handler", 0, 1, 2, 0, 0);
    Object seen;
    @Override public int run(int label, Fiber f) {
      seen = f.r[0];
      f.clearResultBank();
      f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class CatchAll extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w185-catchall", 0, 1, 0, 0);
    int calls;
    @Override public int run(int label, Fiber f) {
      calls++;
      f.clearResultBank();
      f.r[0] = "caught";
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class InvokeControl extends Code {
    final PromptTag tag;
    final Object handler;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w185-control-site", 0, 0, 0, 0);
    final Info receiver =
        Info.block(this, 1, Abi.RETURN_POINT, "w185-receiver", 0, 0, 0, 0);
    InvokeControl(PromptTag tag, Object handler) {
      this.tag = tag;
      this.handler = handler;
    }
    @Override public int run(int label, Fiber f) {
      f.pushInfo(receiver);
      return PromptTagOps.control0(f, tag, handler);
    }
    @Override public Info info(int label) { return label == 0 ? entry : receiver; }
  }

  private static final class Fill extends Code {
    private static final Fill CODE = new Fill();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "w185-fill", 0, 1, 0, 0);
    private Fill() {}
    @Override public int run(int label, Fiber f) { return f.fault("fill entered"); }
    @Override public Info info(int label) { return FRAME; }
  }

  private static void spill(Fiber f) {
    for (int i = 0; i < Abi.INITIAL_STACK - 2; i++) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("spill reserve");
      }
      f.pushInfo(Fill.FRAME);
    }
  }

  public static void main(String[] args) {
    // Prompt tags are brands: two fresh tags never match.
    PromptTag ta = PromptTag.fresh();
    PromptTag tb = PromptTag.fresh();
    check("w185.fresh-distinct", ta != tb, "fresh tags alias");

    // Missing prompt (STOP bottom): GHC raise, not a fault.
    Fiber missing = fiber(128);
    Handler mh = new Handler();
    int mrc = PromptTagOps.control0(missing, PromptTag.fresh(), mh.entry);
    check("w185.missing-raises",
        mrc == Abi.RAISE && missing.faultMessage() == null && missing.raised != null
            && "user".equals(missing.raised.tag()),
        "status=" + mrc + " fault=" + missing.faultMessage());
    String rendered =
        TopHandler.report("cont_missing_prompt_err", missing.raised.payload());
    String typeLine = "ghc-internal:GHC.Internal.Control.Exception.Base.NoMatchingContinuationPrompt:";
    String messageLine = "GHC.Internal.Exts.control0#: no matching prompt in the current continuation";
    String expected =
        "cont_missing_prompt_err: Uncaught exception " + typeLine + "\n\n" + messageLine + "\n";
    check("w185.rendering-exact", expected.equals(rendered), rendered);
    check("w185.uncaught-haskell", TopHandler.isUncaughtHaskell(missing),
        "not an uncaught Haskell exception");

    // Wrong tag: identity equality never matches a distinct prompt.
    Fiber scoped = fiber(128);
    Ret body = new Ret();
    PromptTag t1 = PromptTag.fresh();
    check("w185.prompt-installs", PromptTagOps.prompt(scoped, t1, body.entry) == 0,
        "prompt install failed");
    Handler wh = new Handler();
    int wrc = PromptTagOps.control0(scoped, PromptTag.fresh(), wh.entry);
    check("w185.wrong-tag-raises",
        wrc == Abi.RAISE && scoped.raised != null
            && "user".equals(scoped.raised.tag()) && scoped.faultMessage() == null,
        "status=" + wrc + " fault=" + scoped.faultMessage());

    // Same tag: capture round-trips; the prompt body is aborted.
    Fiber ok = fiber(4096);
    Ret okBody = new Ret();
    PromptTag t = PromptTag.fresh();
    PromptTagOps.prompt(ok, t, okBody.entry);
    Handler hh = new Handler();
    int orc = PromptTagOps.control0(ok, t, hh.entry);
    check("w185.roundtrip-captures",
        orc == Abi.CONTINUE && ok.faultMessage() == null && ok.raised == null,
        "status=" + orc + " fault=" + ok.faultMessage());
    int drain = Dispatcher.run(ok);
    check("w185.handler-gets-pap",
        drain == Abi.DONE && hh.seen instanceof Pap && ok.r[0] == hh.result
            && okBody.calls == 0,
        "drain=" + drain + " seen=" + hh.seen);

    // A catch# above observes the raise (handler ignoring its argument).
    Fiber caught = fiber(4096);
    CatchAll catcher = new CatchAll();
    if (!CatchFrame.push(caught, catcher.entry, caught.mask)) {
      throw new AssertionError("catch push");
    }
    Handler ch = new Handler();
    InvokeControl site = new InvokeControl(PromptTag.fresh(), ch.entry);
    caught.next = site.entry;
    int cst = Dispatcher.run(caught);
    check("w185.catch-observes",
        cst == Abi.DONE && catcher.calls == 1 && "caught".equals(caught.r[0]),
        "status=" + cst + " calls=" + catcher.calls);

    // Contract violations keep their exact engine faults (no conversion).
    Fiber bad = fiber(128);
    int brc = PromptTagOps.control0(bad, PromptTag.fresh(), new Object());
    check("w185.bad-handler-passthrough",
        brc == Abi.FAULT && bad.raised == null
            && "control0 requires an applicable handler".equals(bad.faultMessage()),
        "status=" + brc + " fault=" + bad.faultMessage());
    Fiber ntag = fiber(128);
    Handler nh = new Handler();
    int nrc = PromptTagOps.control0(ntag, null, nh.entry);
    check("w185.null-tag-passthrough",
        nrc == Abi.FAULT && ntag.raised == null
            && "control0 capture rejected: invalid tag or masking state"
                .equals(ntag.faultMessage()),
        "status=" + nrc + " fault=" + ntag.faultMessage());

    // Underflow edge: dangling word payload fails closed (fault, no crash).
    Fiber dangling = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    if (!dangling.reserve(1, 0)) {
      throw new AssertionError("dangling reserve");
    }
    dangling.pushW(77L);
    Handler dh = new Handler();
    int drc = PromptTagOps.control0(dangling, PromptTag.fresh(), dh.entry);
    check("w185.dangling-passthrough",
        drc == Abi.FAULT && dangling.raised == null
            && "control0 capture rejected: dangling stack word payload"
                .equals(dangling.faultMessage()),
        "status=" + drc + " fault=" + dangling.faultMessage());

    // Segmented stack: a prompt across the underflow link still matches,
    // and a foreign tag still raises instead of crashing.
    Fiber seg = fiber(65536);
    spill(seg);
    Ret segBody = new Ret();
    PromptTag st = PromptTag.fresh();
    PromptTagOps.prompt(seg, st, segBody.entry);
    Handler sh = new Handler();
    int src = PromptTagOps.control0(seg, st, sh.entry);
    check("w185.segmented-present",
        src == Abi.CONTINUE && seg.raised == null && seg.faultMessage() == null,
        "status=" + src + " fault=" + seg.faultMessage());
    Fiber segMiss = fiber(65536);
    spill(segMiss);
    Ret segMissBody = new Ret();
    PromptTagOps.prompt(segMiss, PromptTag.fresh(), segMissBody.entry);
    Handler smh = new Handler();
    int smrc = PromptTagOps.control0(segMiss, PromptTag.fresh(), smh.entry);
    check("w185.segmented-missing",
        smrc == Abi.RAISE && segMiss.raised != null
            && "user".equals(segMiss.raised.tag()),
        "status=" + smrc + " fault=" + segMiss.faultMessage());

    // The composed engine faults this conversion keys on.
    Fiber eng = fiber(128);
    Handler eh = new Handler();
    int erc = ContinuationOps.control0(eng, PromptTag.fresh(), eh.entry);
    check("w185.engine-composition",
        erc == Abi.FAULT
            && "control0 capture rejected: capture barrier before matching prompt"
                .equals(eng.faultMessage()),
        "status=" + erc + " fault=" + eng.faultMessage());

    System.out.println("w185-continuations-driver PASS");
  }
}
"""


# Exact fixed span excised for the pre-fix replay: the conversion must go
# while the engine-direct delegation stays, so the replay still compiles.
FIXED_CONTROL0_SPAN = """\
  public static int control0(Fiber f, PromptTag tag, Object handler) {
    int status = ContinuationOps.control0(f, tag, handler);
    if (status == Abi.FAULT && isNoPromptMatched(f.faultMessage())) {
      // The engine rejected before any stack mutation (See Note
      // [Missing-prompt raise for control0#]), so clearing the fault and
      // raising unwinds the intact stack exactly like a native raise.
      f.clearFault();
      return raiseNoMatchingPrompt(f);
    }
    return status;
  }
"""

PREFIX_REPLAY_CONTROL0 = """\
  public static int control0(Fiber f, PromptTag tag, Object handler) {
    return ContinuationOps.control0(f, tag, handler);
  }
"""

FIXED_FAMILY_SPAN = 'private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.PromptTagOps");'
PREFIX_FAMILY_SPAN = 'private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ContinuationOps");'


def _fix_predicate(source: str) -> bool:
    """True when the missing-prompt raise conversion is present."""
    return (
        "public static int control0(Fiber f, PromptTag tag, Object handler)"
        in source
        and "isNoPromptMatched(f.faultMessage())" in source
        and "raiseNoMatchingPrompt(f)" in source
    )


def _family_predicate(source: str) -> bool:
    """True when codegen emits the raising entry with the same descriptor."""
    return FIXED_FAMILY_SPAN in source and "MethodTypeDesc.of(" in source


def _pre_fix_synthesis(source: str) -> str:
    if FIXED_CONTROL0_SPAN not in source:
        raise AssertionError(
            "control0 span changed; update the synthesis replay")
    replay = source.replace(FIXED_CONTROL0_SPAN, PREFIX_REPLAY_CONTROL0, 1)
    if _fix_predicate(replay):
        raise AssertionError("synthesis replay still passes the predicate")
    return replay


def _pre_fix_family(source: str) -> str:
    if FIXED_FAMILY_SPAN not in source:
        raise AssertionError(
            "family CD_OPS span changed; update the synthesis replay")
    return source.replace(FIXED_FAMILY_SPAN, PREFIX_FAMILY_SPAN, 1)


def _compile(tree: Path, sources: list[Path], classpath: str) -> None:
    javac = _javac()
    assert javac is not None
    out = tree / "classes"
    out.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [str(javac), "-d", str(out), "-cp", classpath,
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac failed:\n" + proc.stdout + proc.stderr)


def _run_java(classpath: str) -> subprocess.CompletedProcess:
    home = _java_home()
    assert home is not None
    return subprocess.run(
        [str(home / "bin" / "java"), "-Xmx1g", "-cp", classpath, DRIVER_MAIN],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


GREEN_LEGS = (
    "ok w185.fresh-distinct",
    "ok w185.missing-raises",
    "ok w185.rendering-exact",
    "ok w185.uncaught-haskell",
    "ok w185.wrong-tag-raises",
    "ok w185.prompt-installs",
    "ok w185.roundtrip-captures",
    "ok w185.handler-gets-pap",
    "ok w185.catch-observes",
    "ok w185.bad-handler-passthrough",
    "ok w185.null-tag-passthrough",
    "ok w185.dangling-passthrough",
    "ok w185.segmented-present",
    "ok w185.segmented-missing",
    "ok w185.engine-composition",
    "w185-continuations-driver PASS",
)


class PixelW185ContinuationsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ops = RTS_SRC.read_text(encoding="utf-8")
        cls.family = FAMILY_SRC.read_text(encoding="utf-8")
        cls.prompt_family = PROMPT_FAMILY_SRC.read_text(encoding="utf-8")
        cls.frame = FRAME_SRC.read_text(encoding="utf-8")
        cls.green = None
        cls.red = None
        home = _java_home()
        javac = _javac()
        if not (RTS.is_dir() and home is not None and javac is not None
                and (home / "bin" / "java").is_file()):
            return
        # Retained for the class lifetime; cleaned in tearDownClass.
        cls._tmp = tempfile.TemporaryDirectory(prefix="w185-cont-")
        work = Path(cls._tmp.name)
        driver = work / (DRIVER_MAIN + ".java")
        driver.write_text(DRIVER_SRC, encoding="utf-8")
        _compile(work / "driver", [driver], str(RTS))
        cls._driver = str(work / "driver" / "classes")
        cls.green = _run_java(cls._driver + os.pathsep + str(RTS))
        red_src = work / "red" / "ghcjvm" / "rts"
        red_src.mkdir(parents=True)
        (red_src / "PromptTagOps.java").write_text(
            _pre_fix_synthesis(cls.ops), encoding="utf-8")
        _compile(work / "red", [red_src / "PromptTagOps.java"], str(RTS))
        cls.red = _run_java(
            str(work / "red" / "classes") + os.pathsep + cls._driver
            + os.pathsep + str(RTS))

    @classmethod
    def tearDownClass(cls):
        tmp = getattr(cls, "_tmp", None)
        if tmp is not None:
            tmp.cleanup()

    def _need_runtime(self):
        if self.green is None or self.red is None:
            self.skipTest(
                "runtime legs need the built RTS and a JDK "
                "(make rts-build-fast inside nix develop)")

    def test_regression_fix_predicate(self):
        """Pre-fix synthesis fails the predicate; fixed source passes."""
        replay = _pre_fix_synthesis(self.ops)
        self.assertFalse(_fix_predicate(replay),
                         "predicate must fail on the pre-fix replay")
        self.assertTrue(_fix_predicate(self.ops),
                        "predicate must pass on the fixed source")

    def test_regression_family_predicate(self):
        """Pre-fix family synthesis fails; fixed emission passes."""
        replay = _pre_fix_family(self.family)
        self.assertFalse(_family_predicate(replay),
                         "predicate must fail on the engine-direct replay")
        self.assertTrue(_family_predicate(self.family),
                        "predicate must pass on the fixed family")

    def test_regression_runtime_red_then_green(self):
        """Pre-fix overlay faults the missing prompt; fixed tree raises."""
        self._need_runtime()
        assert self.red is not None and self.green is not None
        self.assertNotEqual(
            self.red.returncode, 0,
            "pre-fix overlay must fail:\n" + self.red.stdout + self.red.stderr)
        self.assertIn("NOT OK w185.missing-raises", self.red.stdout)
        self.assertIn(ENGINE_BARRIER, self.red.stdout)
        self.assertEqual(
            self.green.returncode, 0,
            "fixed tree must pass:\n" + self.green.stdout + self.green.stderr)
        self.assertIn("w185-continuations-driver PASS", self.green.stdout)

    def test_positive_runtime_green(self):
        """Every valid round-trip and raise leg passes end to end."""
        self._need_runtime()
        assert self.green is not None
        self.assertEqual(self.green.returncode, 0,
                         self.green.stdout + self.green.stderr)
        for leg in GREEN_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, self.green.stdout)

    def test_positive_exact_ghc_text(self):
        """The uncaught rendering is byte-identical to the GHC oracle."""
        self._need_runtime()
        assert self.green is not None
        # The driver compares the TopHandler rendering byte-for-byte
        # against its embedded oracle; here the embedded oracle is tied
        # to this module's pinned oracle strings so neither can drift.
        self.assertIn("ok w185.rendering-exact", self.green.stdout)
        for text in (ORACLE_TYPE, ORACLE_MESSAGE):
            with self.subTest(text=text):
                self.assertIn(text, DRIVER_SRC)

    def test_positive_note_discipline(self):
        """Exactly one Note definition with See references at use sites."""
        defs, refs = lint.scan_notes(
            RTS_SRC, "jvm/rts/src/ghcjvm/rts/PromptTagOps.java", ".java")
        mine_defs = [d for d in defs if d["title"] == NOTE_TITLE]
        mine_refs = [r for r in refs if r["title"] == NOTE_TITLE]
        self.assertEqual(
            len(mine_defs), 1,
            "expected exactly one Note [%s], got %s" % (NOTE_TITLE, mine_defs))
        self.assertGreaterEqual(
            len(mine_refs), 3,
            "expected See references at the entry/helpers, got %s" % mine_refs)
        fam_defs, fam_refs = lint.scan_notes(
            FAMILY_SRC,
            "jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java", ".java")
        fam_mine = [r for r in fam_refs if r["title"] == NOTE_TITLE]
        self.assertGreaterEqual(
            len(fam_mine), 1,
            "expected the family to See the Note, got %s" % fam_refs)
        self.assertFalse(
            [d for d in fam_defs if d["title"] == NOTE_TITLE],
            "the Note definition must live in PromptTagOps only")

    def test_positive_emission_targets(self):
        """Prompt-side emission and frame shape are unchanged and exact."""
        self.assertIn('ClassDesc.of("ghcjvm.rts.PromptTagOps")', self.family)
        self.assertIn(
            "MethodTypeDesc.of(CD_int, CD_FIBER, CD_TAG, CD_Object)",
            self.family)
        self.assertIn('ClassDesc.of("ghcjvm.rts.PromptTagOps")',
                      self.prompt_family)
        self.assertIn('"fresh"', self.prompt_family)
        self.assertIn('"prompt"', self.prompt_family)
        self.assertIn("CD_PROMPT_OPS", self.prompt_family)
        self.assertIn('Abi.RETURN_POINT, "<prompt>", 0, 1, 0, 1', self.frame)
        self.assertIn("f.popR(); // own Info", self.frame)
        self.assertIn("f.popR(); // saved PromptTag", self.frame)

    def test_positive_constants_pinned(self):
        """Oracle strings and engine compositions are pinned in source."""
        for text in (ORACLE_TYPE, ORACLE_MESSAGE):
            with self.subTest(text=text):
                self.assertIn(text, self.ops)
        for text in (ENGINE_MISSING, ENGINE_BARRIER):
            with self.subTest(text=text):
                self.assertIn(text, self.ops)
        # The engine-composed fault texts live in the engine; the
        # driver pins them at runtime through the passthrough legs.
        self.assertIn(ENGINE_BAD_HANDLER, DRIVER_SRC)
        self.assertIn("invalid tag or masking state", DRIVER_SRC)
        self.assertIn("dangling stack word payload", DRIVER_SRC)

    def test_negative_passthrough_green(self):
        """Corrupt/contract-violating inputs fail closed with no raise."""
        self._need_runtime()
        assert self.green is not None
        self.assertEqual(self.green.returncode, 0,
                         self.green.stdout + self.green.stderr)
        for leg in ("ok w185.bad-handler-passthrough",
                    "ok w185.null-tag-passthrough",
                    "ok w185.dangling-passthrough",
                    "ok w185.engine-composition"):
            with self.subTest(leg=leg):
                self.assertIn(leg, self.green.stdout)

    def test_negative_no_silent_refusal_weakening(self):
        """The converter keys on both compositions, never a bare prefix."""
        self.assertIn("MISSING_PROMPT_FAULT", self.ops)
        self.assertIn("CAPTURE_BARRIER_FAULT", self.ops)
        self.assertIn("isNoPromptMatched", self.ops)
        self.assertNotIn("startsWith", self.ops)
        self.assertNotIn("contains(", self.ops)


if __name__ == "__main__":
    unittest.main()

