# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend CLR console-handle signature triad (INV-QUAL-007).

Defect: the CLR lowerer declared ``System.Console.get_Out`` /
``get_Error`` with an ``object`` return (``TObject``) while the .NET 10
framework returns ``System.IO.TextWriter``. CoreCLR resolves a
``MemberRef`` by exact signature, so every canonical program that
touched stdout/stderr died live with ``MissingMethodException``
(observed on ``tier1/fib`` under .NET 10), even though the image
passed the pure-Haskell PE/CLI verifier. The fix (``native-hs/clr/
JstgToCil.hs``) declares the true ``TextWriter`` return on both sites,
tracks the handle lanes statically (``TextWriter`` locals for
``hPutStr2``, ``StreamWriter`` locals for ``withFile1`` with a sound
``StreamWriter``-to-``TextWriter`` upcast arm), so both runtime
resolution and ``callvirt`` verification agree.

Test triad (INV-QUAL-007) for this defect:

* Regression: the exact pre-fix shape (``TObject``-returned console
  sites) is asserted absent and the fixed shape present; a live
  ``tier1/fib`` CLR cell pairs through the real runner contract when
  the ``ghc`` + compiler + ``dotnet`` toolchain is present (and
  skips honestly otherwise).
* Positive (+): valid handle-lowering shapes are present (upcast arm,
  typed handle slots); live CLR cells pair with byte-identical stdout
  and a passing 2-seed canary against pinned native GHC on ``fib``,
  ``tak`` and ``collatz`` when the toolchain is present.
* Negative (-): tampered/constant canaries, SHA mismatches, unknown
  statuses and corrupt assemblies refuse deterministically (fail
  closed, no pairing, no ratio).

Second defect in the same slice (found live after the console-site
fix): ``lowerGetArgs`` emitted the outer argv cons cell as
``(tag, head, tail, zero-lanes, pads)`` instead of the canonical
``(tag, zero-lanes, head, tail, pads)`` order (see ``consCell`` /
``lowerConShape``). Object payloads landed in the ``x0``/``x1`` int
lanes, so every CLR program that parses argv died in host
verification with ``InvalidProgramException`` when the entry glue
was JITted (observed on ``tier1/fib`` once the console MemberRefs
resolved). The fix (``native-hs/clr/JstgToCil.hs``) builds the entry
cell with ``consCell`` in canonical lane order.

Test triad (INV-QUAL-007) for the argv-lane defect:

* Regression: the exact pre-fix shape (head/tail emitted before the
  zero lanes in the ``canon$args`` loop) is asserted absent and the
  ``consCell`` shape present; the result carrier is asserted in
  ``Solo#`` order (spine in ``item1``, null state in ``item2``) and
  the ``wrapUnit2`` (state-lane) order asserted absent; the same live
  ``tier1/fib`` CLR cell below is the live reproducer (it parses
  ``--seed``/``--metrics-out`` through ``getArgs2`` before anything
  prints, so it cannot pair while the lanes are wrong).
* Positive (+): the seeded canary (seed 2 changes the program's byte
  output) proves argv parsing works end-to-end: native and CLR must
  agree on both seeds, which is only possible if ``getArgs2``
  delivers the real argument vector on both sides.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.

Third defect in the same slice (found live after the entry-cell
fix): ``lowerGetArgs`` wrapped the finished spine with ``wrapUnit2``
(``V2(null, acc)``), but the ``$walloca`` composition returns
``Solo#`` (single binder), which the lowerer projects from ``item1``
like every other ``ConTuple 1`` value (see ``nested``,
``tupleProj``, ``multiProjectNested``). The spine rode the state
lane, so ``parseArgs`` received null and every CLR program died in
``concatSplit`` with ``NullReferenceException`` (observed on
``tier1/fib`` with zero arguments as well as with ``--seed``).
The fix builds the carrier in ``Solo#`` order (``V2(acc, null)``).
``lowerWithFile`` keeps ``wrapUnit2``: its result is a genuine
two-binder state pair whose state rides ``item1``.

Test triad (INV-QUAL-007) for the carrier-order defect:

* Regression: the exact pre-fix shape (``wrapUnit2 [ILdLoc
  accSlot]`` in the ``canon$args`` epilogue) is asserted absent and
  the ``Solo#`` shape present; the same live ``tier1/fib`` CLR cell
  below is the live reproducer (``concatSplit`` faults on entry when
  ``raw`` is null, even with an empty argument vector).
* Positive (+): the seeded canary (seed 2 changes the program's byte
  output) proves argv parsing works end-to-end: native and CLR must
  agree on both seeds, which is only possible if ``getArgs2``
  delivers the real argument vector on both sides.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.

Fourth defect in the same slice (found live after the carrier-order
fix): the framework-string unpacker planted a boxed ``Int64`` in
the ``[Char]`` head lane, but generic home code cases list
elements as ``C#`` and reads the ordinal from ``x0``; the tag read
off the box faulted live with ``NullReferenceException`` in
``splitEqArg`` (observed on ``tier1/fib`` with ``--seed`` once
``parseArgs`` received a real spine). The fix plants a ``C#`` cell
(see ``charCell``) and rewires all four hand-rolled char readers
(``spineToString``, ``eqString``, assoc-list lookup, number
parser) to the ``x0`` lane with a tag check, matching generic
case projection exactly.

Test triad (INV-QUAL-007) for the char-cell defect:

* Regression: the exact pre-fix shapes (boxed-``Int64`` head in
  the unpacker, ``IUnboxAny`` reads in the four readers) are
  asserted absent and the ``C#`` shapes present; the same live
  ``tier1/fib`` CLR cell below is the live reproducer (argv
  strings flow through ``splitEqArg`` before anything prints).
* Positive (+): the seeded canary proves end-to-end string
  handling (parsing, ``lookupExtra``, result rendering) on
  ``fib``, ``tak`` and ``collatz``.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.

Fifth defect in the same slice (found live after the images
started executing): the ``Thunk`` synchronization sites declared
by-value framework signatures — ``Volatile.Read(object)``,
``Volatile.Write(object, object)`` and
``Interlocked.CompareExchange(object, object, object)`` — but the
framework only provides ``ref`` (managed-pointer) locations, and
the generic ``Volatile`` methods additionally require the open
generic definition (``MVAR`` placeholders in the ``MemberRef``,
instantiated at ``T = object`` via ``MethodSpec``). CoreCLR
resolves ``MemberRef`` by exact signature, so the first forcing
thunk died live with ``MissingMethodException`` (observed on
``tier1/fib`` under .NET 10 once images passed verification).
The fix (``native-hs/clr/GhcClrRtsGen.hs``) declares the open
generic definitions over ``TMVar 0`` with ``TByRef`` location
parameters (``fromResult`` precedent), backed by ``TByRef``
managed-pointer support in the signature codec
(``native-hs/clr/CilAst.hs``, ``native-hs/clr/CilBlobSig.hs``:
``ELEMENT_TYPE_BYREF`` 0x10) with fail-closed writer rules
(no type token, not blittable) in
``native-hs/clr/CilDllWriter.hs``.

Test triad (INV-QUAL-007) for the thunk-sync defect:

* Regression: the exact pre-fix by-value shapes are asserted
  absent and the open-generic ``TByRef`` shapes present; the same
  live ``tier1/fib`` CLR cell below is the live reproducer (every
  forcing thunk publishes through ``Thunk.Publish``).
* Positive (+): the live legs below pair only when forcing,
  claiming (``CompareExchange``) and publishing (``Volatile``)
  all resolve against the real framework.
* Negative (-): a ``TByRef`` in an instruction type-token
  position is refused closed (no token), and the shared
  canary/tamper/corrupt legs below refuse forged output the same
  way.

Sixth defect in the same slice (found live after the images
executed): a zero-argument ``jumped-to`` join point is a callable
control-flow target, but the lowerer only lambda-lifted closures
with a nonempty argument list, so every nullary join fell through
to the thunk arms: the let pre-allocated a null slot that shadowed
the (never-emitted) method, and call sites loaded null instead of
calling. The image died live with ``NullReferenceException`` in a
lifted local (observed on ``tier1/fib`` in
``runBenchmark1$l0``). The fix (``native-hs/clr/JstgToCil.hs``)
lifts nullary joins to methods exactly like functions
(``collectLocalFuns``, ``lowerLetRhs``), records the join flag on
the callee (``LocalCallee.lcJoin`` via ``extendLocal``), always
direct-calls nullary joins at call sites instead of building a Pap,
and skips the null-slot pre-allocation for lifted locals.

Test triad (INV-QUAL-007) for the nullary-join defect:

* Regression: the exact pre-fix shapes (argument-count-only
  lifting guard, bare ``null args`` Pap arm, unconditional null
  slot) are asserted absent and the join-lifting shapes present;
  the same live ``tier1/fib`` CLR cell below is the live
  reproducer (``runBenchmark1$l0`` is a lifted nullary join).
* Positive (+): the live legs below pair only when lifted join
  calls resolve to real methods on ``fib``, ``tak`` and
  ``collatz``.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.

Seventh defect in the same slice (found live after the join fix,
by disassembling the built image): the per-assembly ``PapApplyK``
dispatch compared the Pap code and branched to the very next
instruction (a no-op), so every Pap application unconditionally
ran arm 0's body instead of its own code's arm. Applied
higher-order values over-applied (arm 0 has arity 1) and the
dispatch returned null; the harness ``prepare`` Pap died live with
``NullReferenceException`` in ``runBenchmark1$l0`` on ``tier1/fib``
(and identically on ``tak``). The fix (``native-hs/clr/
JstgToCil.hs`` ``targetArm``) skips a non-matching arm's body and
tries the next arm; every body path still ends in ``ret``.

Test triad (INV-QUAL-007) for the dispatch defect:

* Regression: the exact pre-fix shape (``beq`` to the immediately
  following label with the body inline) is asserted absent and the
  skip shape present; the same live ``tier1/fib`` CLR cell below is
  the live reproducer (``PapApply2`` of the ``prepare`` Pap must
  reach the ``prepare`` arm, not arm 0).
* Positive (+): the live legs below pair only when every Pap
  application in ``fib``, ``tak`` and ``collatz`` dispatches to its
  own code's arm.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.

Eighth defect in the same slice (found live once Pap
applications dispatched): the monotonic-clock readout called a
``get_Frequency`` method on ``System.Diagnostics.Stopwatch``,
but ``Frequency`` is a static readonly field, not a property, so
CoreCLR MemberRef resolution died live with
``MissingMethodException`` in the timed loop
(``runBenchmark1$l2$w`` on ``tier1/fib``). The fix
(``native-hs/clr/JstgToCil.hs`` ``lowerClockMonotonic``) loads the
static field (``ldsfld``) instead of calling a getter.

Test triad (INV-QUAL-007) for the clock-readout defect:

* Regression: the exact pre-fix shape (a ``get_Frequency``
  method ``CallSite``) is asserted absent and the static-field
  load present; the same live ``tier1/fib`` CLR cell below is the
  live reproducer (every timed iteration reads the clock).
* Positive (+): the live legs below pair only when the clock
  readout resolves on ``fib``, ``tak`` and ``collatz``.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.

Ninth defect in the same slice (found live once the clock
resolved, by disassembling the built image): scalar self-calls in
tail position carry the ``tail.`` prefix, but case-alt and join
continuations append forwarding branch/nop sleds after the call,
so the prefix is not immediately followed by ``ret`` and host
verification fails with ``InvalidProgramException`` at JIT time
(observed live in the ``tak``/``collatz`` workers
``$wtak$fiber``/``$wgo$fiber``). The fix (``native-hs/clr/
JstgToCil.hs`` ``finishBody`` via ``fixTailCalls``, see Note [Tail
call verification]) strips the prefix from every ``tail.`` call
the method epilogue does not immediately return from; a plain
call with the same continuation is semantically identical.

Test triad (INV-QUAL-007) for the tail-prefix defect:

* Regression: the normalizer is asserted present on every
  ``finishBody`` path and the ``Note [Tail call verification]``
  pair present; the live ``tak``/``collatz`` CLR cells below are
  the live reproducers (their workers end in tail self-calls).
* Positive (+): the live legs below pair only when every worker
  tail call verifies on ``fib``, ``tak`` and ``collatz``.
* Negative (-): the shared canary/tamper/corrupt legs below refuse
  forged argv-dependent output the same way.
"""

from __future__ import annotations

import argparse
import glob
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

LOWERER = ROOT / "native-hs" / "clr" / "JstgToCil.hs"
RTSGEN = ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs"
BLOBSIG = ROOT / "native-hs" / "clr" / "CilBlobSig.hs"
WRITER = ROOT / "native-hs" / "clr" / "CilDllWriter.hs"
COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUN_TIMEOUT = 600


def which(name: str) -> str | None:
    return shutil.which(name)


def find_dotnet() -> str | None:
    """Resolve a ``dotnet`` host tool: PATH first, then the pinned Nix
    store SDK (``dotnet --version`` must answer)."""
    found = which("dotnet")
    if found:
        return found
    for candidate in sorted(glob.glob("/nix/store/*dotnet-sdk-wrapped*/bin/dotnet")):
        try:
            proc = subprocess.run([candidate, "--version"], capture_output=True,
                                  timeout=120)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0:
            return candidate
    return None


def live_tools() -> tuple[str, str, str] | None:
    """Return ``(ghc, compiler, dotnet)`` when live CLR execution is
    possible, else ``None`` (the live legs skip honestly)."""
    ghc = which("ghc")
    dotnet = find_dotnet()
    if ghc is None or dotnet is None or not COMPILER.is_file():
        return None
    return (ghc, str(COMPILER), dotnet)


def ghc_libdir(ghc: str) -> str | None:
    """Resolve ``ghc --print-libdir`` (what ``main()`` threads into
    ``run_cell``); ``None`` when the toolchain cannot answer, in which
    case the live legs skip honestly."""
    try:
        proc = subprocess.run([ghc, "--print-libdir"], capture_output=True,
                              timeout=60)
        return (proc.stdout or b"").decode("utf-8", "replace").strip().splitlines()[0]
    except (subprocess.TimeoutExpired, IndexError, OSError):
        return None


def make_args(ghc: str, compiler: str, dotnet: str) -> argparse.Namespace:
    return argparse.Namespace(
        suite=str(SUITE_DIR),
        harness_dir=str(HARNESS_DIR),
        compiler=compiler,
        ghc=ghc,
        dotnet=dotnet,
        wasmtime=which("wasmtime") or "wasmtime",
        node=which("node") or "node",
        clang=which("clang") or "clang",
        out="/dev/null",
        tiers="tier1",
        targets="clr",
        iterations=2,
        warmup=1,
        seed=1,
        timeout=RUN_TIMEOUT,
        keep_work=False,
        libdir=ghc_libdir(ghc),
    )


def tier1_cell(benchmark: str) -> dict:
    cells = cmb.load_cells(SUITE_DIR, ["tier1"])
    return next(c for c in cells if c["benchmark"] == benchmark)


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs.

    Every live leg still compiles and executes in its own disjoint
    per-cell subdirectory (``run_cell`` namespaces by
    tier/benchmark/variant/target below the given root), so cells
    stay isolated and deterministic; sharing only the parent
    directory avoids recreating the OS temporary directory per
    benchmark while ``tearDownClass`` leaves no repo or ``/tmp``
    leaks behind.
    """

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="clr-handles-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._live_tmp is not None:
            cls._live_tmp.cleanup()
            cls._live_tmp = None
        super().tearDownClass()

    def live_work(self, *parts: str) -> Path:
        assert self._live_tmp is not None
        work = Path(self._live_tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionConsoleHandleTests(SharedLiveWorkdir, unittest.TestCase):
    """regression leg: the MissingMethodException reproducer stays fixed."""

    def test_console_sites_carry_textwriter_return(self) -> None:
        """Both console call sites declare the true framework return.

        The pre-fix bug declared ``TObject`` here; CoreCLR MemberRef
        resolution matches the exact signature, so ``object`` never
        resolved to ``Console.Out``/``Console.Error`` (reproduced live
        as ``MissingMethodException`` on tier1/fib)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            'CallSite rtConsole "get_Out" False [] (TClass rtTextWriter) []',
            text, msg="get_Out must return TextWriter, not object")
        self.assertIn(
            'CallSite rtConsole "get_Error" False [] (TClass rtTextWriter) []',
            text, msg="get_Error must return TextWriter, not object")
        self.assertNotRegex(
            text, re.compile(r'CallSite rtConsole "get_(Out|Error)"[^\n]*TObject'),
            msg="no console site may declare an object return")

    def test_handle_value_positions_typed_textwriter(self) -> None:
        """stdout/stderr in value position produce the TextWriter lane.

        A mistyped producer would force every consumer through a
        ``castclass`` (or worse, reintroduce the unresolvable
        ``object``-typed call); the lane must be TextWriter end to end.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            "return (TClass rtTextWriter, [ICall consoleOutSite])", text)
        self.assertIn(
            "return (TClass rtTextWriter, [ICall consoleErrSite])", text)

    def test_live_fib_pairs_through_runner(self) -> None:
        """Live regression proof: tier1/fib pairs CLR vs native GHC.

        This is the exact failing program from the defect report: it
        writes through both console handles via BenchmarkHarness, so a
        regressed MemberRef signature fails this cell (no pairing, no
        ratio) instead of passing silently."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet)
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        work = self.live_work("fib")
        cell = cmb.run_cell(dict(tier1_cell("fib")), "clr", args,
                            HARNESS_DIR, SUITE_DIR, work / "cells")
        self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                         msg=f"fib CLR cell did not pair: {cell.get('note')}")
        self.assertTrue(cell["seeded_canary_passed"],
                        msg=f"fib canary failed: {cell.get('seeded_canary_note')}")


    def test_getargs_outer_cons_uses_canonical_lane_order(self) -> None:
        """The argv entry cell is built in canonical lane order.

        The pre-fix bug emitted ``(tag, head, tail, zero-lanes, ...)``
        for the outer argument spine, planting object payloads in the
        ``x0``/``x1`` int lanes; the host verifier rejects that method
        with ``InvalidProgramException`` at JIT time (reproduced live
        on tier1/fib). The fix builds the entry cell with
        ``consCell``: tag, zero lanes, head, tail, pads."""
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("lowerGetArgs [_, _, _, _] = do")
        end = text.index("lowerGetArgs _ =")
        body = text[start:end]
        self.assertIn(
            "consCell consTag elemSpine [ILdLoc accSlot]", body,
            msg="argv entry cell must use consCell lane order")
        self.assertNotIn(
            "++ elemSpine\n          ++ [ILdLoc accSlot]", body,
            msg="head/tail must not precede the zero lanes")

    def test_getargs_result_uses_solo_carrier_order(self) -> None:
        """The argv result carrier holds the spine in ``item1``.

        The ``$walloca`` composition returns ``Solo#`` (single
        binder), projected from ``item1`` like every other
        ``ConTuple 1`` value. The pre-fix bug wrapped the spine
        with ``wrapUnit2`` (``V2(null, acc)``), planting it in the
        state lane; ``parseArgs`` received null and the image died
        live in ``concatSplit`` with ``NullReferenceException``
        (reproduced on tier1/fib with zero arguments too).
        ``lowerWithFile`` keeps ``wrapUnit2`` (two-binder pair)."""
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("lowerGetArgs [_, _, _, _] = do")
        end = text.index("lowerGetArgs _ =")
        body = text[start:end]
        self.assertIn(
            "[ILdLoc accSlot, ILdNull, INewObj valueTuple2Ctor]", body,
            msg="argv spine must ride item1 (Solo# order)")
        self.assertNotIn(
            "wrapUnit2 [ILdLoc accSlot]", body,
            msg="argv spine must not ride the state lane")

    def test_char_heads_use_generic_cell_shape(self) -> None:
        """Unpacked ``[Char]`` heads are ``C#`` cells, not boxed integers.

        The framework-string unpacker planted a boxed ``Int64`` in
        the ``r0`` head lane, but generic home code cases ``[Char]``
        elements as ``C#`` and reads the ordinal from ``x0``; the
        tag read off the box faulted live with
        ``NullReferenceException`` in ``splitEqArg`` (reproduced on
        tier1/fib with ``--seed``). The fix plants a ``C#`` cell
        (see ``charCell``) and all four hand-rolled readers
        (``spineToString``, ``eqString``, assoc lookup, number
        parser) read the ordinal from the ``x0`` lane with a tag
        check, matching generic case projection exactly."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            'charConKey = "ghc-internal.GHC.Internal.Types.C#"', text,
            msg="C# cells need a table-driven constructor key")
        start = text.index("dotnetStringToSpine pushStr pushTail = do")
        end = text.index("lowerPutStr", start)
        body = text[start:end]
        self.assertIn("charCell charTag", body,
                      msg="unpacker must plant C# cells in r0")
        self.assertNotIn("IBox TInt64", body,
                         msg="no boxed-integer char heads")
        self.assertIn("ILdFld (conDataXLanes !! 0)", text,
                      msg="readers must take the ordinal from x0")
        self.assertNotIn(
            "[ILdLoc slot, ILdFld (conDataRLanes !! 0), IUnboxAny TInt64]",
            text,
            msg="no unboxed-integer char-head reads remain")
        self.assertNotIn(", IUnboxAny TInt64, IConv ConvU2", text,
                         msg="no unboxed-integer render reads remain")

    def test_stringbuilder_append_carries_builder_return(self) -> None:
        """The ``StringBuilder.Append(char)`` site declares the true
        framework return (``StringBuilder``, not ``object``).

        Same defect class as the console sites: CoreCLR MemberRef
        resolution matches the exact signature, so an ``object``
        return dies live with ``MissingMethodException`` (observed on
        tier1/fib under .NET 10 once the console lanes were fixed).
        The result is immediately popped; no consumer coerces it."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            'CallSite rtStringBuilder "Append" True [] (TClass rtStringBuilder) [TChar]',
            text, msg="Append(char) must return StringBuilder, not object")
        self.assertNotRegex(
            text, re.compile(r'CallSite rtStringBuilder "Append"[^\n]*TObject'),
            msg="no StringBuilder.Append site may declare an object return")

    def test_thunk_sync_sites_declare_byref_open_generics(self) -> None:
        """The ``Thunk`` sync sites declare exact framework signatures.

        Same defect class as the console sites: CoreCLR resolves a
        ``MemberRef`` by exact signature, so by-value
        ``Volatile.Read(object)``, ``Volatile.Write(object, object)``
        and ``CompareExchange(object, object, object)`` die live
        with ``MissingMethodException`` (observed on tier1/fib under
        .NET 10 once images passed verification). The fix declares
        the open generic definitions over ``TMVar 0`` with
        ``TByRef`` locations (``fromResult`` precedent),
        instantiated at ``T = object`` via ``MethodSpec``."""
        text = RTSGEN.read_text(encoding="utf-8")
        self.assertIn(
            'CallSite sysVolatile "Write" False\n  [TObject] TVoid [TByRef (TMVar 0), TMVar 0]',
            text, msg="Volatile.Write<object> needs a byref location")
        self.assertIn(
            'CallSite sysVolatile "Read" False [TObject] (TMVar 0) [TByRef (TMVar 0)]',
            text, msg="Volatile.Read<object> needs a byref location")
        self.assertIn(
            '[TObject] (TMVar 0) [TByRef (TMVar 0), TMVar 0, TMVar 0]',
            text, msg="CompareExchange<object> needs a byref location")
        self.assertNotIn(
            '[TObject] TVoid [TObject, TObject]', text,
            msg="no by-value Volatile.Write shape may remain")
        self.assertNotRegex(
            text, re.compile(r'CallSite sysVolatile "Read" False \[TObject\] TObject \[TObject\]'),
            msg="no by-value Volatile.Read shape may remain")

    def test_byref_codec_and_fail_closed_rules_present(self) -> None:
        """The ``TByRef`` managed-pointer codec exists and refuses closed.

        ``ELEMENT_TYPE_BYREF`` (0x10) round-trips through the
        signature blobs; a ``TByRef`` in an instruction type-token
        position is refused (no token exists for a managed
        pointer), and a ``ref`` P/Invoke parameter keeps the GC
        transition (not blittable, fail safe)."""
        blob = BLOBSIG.read_text(encoding="utf-8")
        self.assertIn("(0x10 :) <$> encodeTypeSig resolve pointeeTy", blob)
        writer = WRITER.read_text(encoding="utf-8")
        self.assertIn("TByRef e -> walkType e", writer)
        self.assertIn("CilDllWriter: byref has no type token", writer)


class RegressionNullaryJoinTests(unittest.TestCase):
    """regression leg: nullary ``jumped-to`` joins lift to methods.

    The pre-fix lowerer only lambda-lifted closures with a nonempty
    argument list, so a zero-argument join point fell through to the
    thunk arms: the let pre-allocated a null slot shadowing the
    never-emitted method and call sites loaded null. Live, the
    image died with ``NullReferenceException`` in a lifted local
    (``tier1/fib`` ``runBenchmark1$l0``)."""

    def test_collect_lifts_nullary_joins(self) -> None:
        """``collectLocalFuns`` lifts nullary joins like functions.

        The pre-fix guard lifted on argument count alone; a
        zero-argument ``jumped-to`` closure must take the lifting
        arm, while every other argument-free closure stays a thunk.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertEqual(text.count('|| update == "jumped-to"'), 2,
                         msg="both lifting guards must cover nullary joins")
        start = text.index("goLocal topName scope (sc, n, funs) b@")
        end = text.index("closeLocalFrees", start)
        body = text[start:end]
        self.assertIn(
            "Ast.AstClosure update _ free args cbody _ _", body)
        self.assertIn(
            '| not (null args) || update == "jumped-to" ->', body)

    def test_join_flag_recorded_on_callee(self) -> None:
        """``extendLocal`` records the nullary-join flag on the callee.

        The flag is what lets call sites tell a join (always a
        saturated direct call, joins never form values) from an
        ordinary nullary local (Pap semantics in value position).
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("isJoin = case bind of", text)
        self.assertIn('null args && update == "jumped-to"', text)
        self.assertIn(", lcJoin :: Bool", text)

    def test_nullary_join_call_sites_bypass_pap(self) -> None:
        """Nullary joins direct-call; other nullary uses keep Pap form.

        The pre-fix call site built a Pap for every nullary use,
        loading the (shadowed, null) slot for a join instead of
        calling its lifted method.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("| null args, not (lcJoin local) -> do", text)
        self.assertNotIn("Just local\n          | null args -> do", text,
                         msg="bare Pap arm must not cover joins")

    def test_lifted_join_skips_null_slot(self) -> None:
        """Lifted locals bind no null slot at the let site.

        Pre-allocating a null slot for a lifted zero-argument join
        would shadow its top-level method, so uses would load null
        instead of calling it. Non-lifted closures still
        pre-allocate as before.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("Just _ -> return (Nothing, [])", text)
        self.assertIn("not a slot value", text)

    def test_lifted_join_rhs_binds_no_value(self) -> None:
        """``lowerLetRhs`` lifts nullary joins instead of inlining.

        Falling through to the strict inline-value arms would
        execute an effectful or diverging join body unconditionally
        at the let site.
        """
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("lowerLetRhs preMap binder rhs = do")
        body = text[start:start + 2000]
        self.assertIn('| not (null args) || update == "jumped-to" -> do',
                      body)


class RegressionPapDispatchTests(unittest.TestCase):
    """regression leg: ``PapApplyK`` dispatches on the Pap code.

    The pre-fix dispatcher compared the code and branched to the
    very next instruction (a no-op), so every Pap application ran
    arm 0's body: applied higher-order values over-applied there
    and the dispatch returned null. Live, the harness ``prepare``
    Pap died with ``NullReferenceException`` in
    ``runBenchmark1$l0`` (``tier1/fib`` and ``tak``)."""

    def test_nonmatching_arm_skips_its_body(self) -> None:
        """A non-matching code tries the next arm, not arm 0's body.

        The pre-fix shape branched to the immediately following
        label with the body inline; the fix skips the body on
        mismatch. Every body path still ends in ``ret``.
        """
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("targetArm :: Int")
        end = text.index("targetArity ::", start)
        body = text[start:end]
        self.assertIn(", IBeq lbl, IBr next]", body)
        self.assertIn('++ "$next")', body)
        self.assertIn("++ [ILabel next])", body)
        self.assertNotIn(
            "        , IBeq lbl]\n        ++ [ILabel lbl] ++ body)", body,
            msg="no-op branch must skip the arm body on mismatch")

    def test_dispatch_falls_closed_on_unknown_code(self) -> None:
        """An unmatched Pap code yields null, never a wrong call.

        The method epilogue stays a fail-closed null return past the
        last arm's skip, so unknown codes cannot execute arm 0.
        """
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("lowerPapApplyMethods targets =")
        end = text.index("targetArm :: Int", start)
        body = text[start:end]
        self.assertIn("(body ++ [ILdNull, IRet])", body)


class RegressionClockReadoutTests(unittest.TestCase):
    """regression leg: the clock reads a static field, not a getter.

    The pre-fix readout called a ``get_Frequency`` method on
    ``System.Diagnostics.Stopwatch``, but ``Frequency`` is a static
    readonly field, so CoreCLR MemberRef resolution died live with
    ``MissingMethodException`` in the timed loop
    (``runBenchmark1$l2$w`` on ``tier1/fib``)."""

    def test_frequency_loads_static_field(self) -> None:
        """``lowerClockMonotonic`` reads ``Frequency`` via ``ldsfld``.

        Same defect class as the console sites: CoreCLR resolves a
        ``MemberRef`` by exact signature, and no ``get_Frequency``
        method exists on the framework type.
        """
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("lowerClockMonotonic = do")
        end = text.index("lowerPrimStub", start)
        body = text[start:end]
        self.assertIn(
            'ILdSFld (FieldRefSite rtStopwatch "Frequency" TInt64)',
            body)
        self.assertNotIn('"get_Frequency"', text,
                         msg="no get_Frequency method call may remain")


class RegressionTailPrefixTests(unittest.TestCase):
    """regression leg: ``tail.`` calls are immediately returned from.

    The pre-fix emitter marked scalar self-calls in tail position
    with the ``tail.`` prefix while case-alt/join continuations
    still appended forwarding sleds after the call, so host
    verification failed with ``InvalidProgramException`` at JIT
    time (``tak``/``collatz`` workers ``$wtak$fiber``/``$wgo$fiber``).
    """

    def test_finish_body_normalizes_tail_calls(self) -> None:
        """Every ``finishBody`` path runs the tail normalizer.

        A ``tail.`` call the method epilogue does not immediately
        return from is a plain call with the same continuation;
        only the unverifiable prefix is gone (see Note [Tail call
        verification]).
        """
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("finishBody :: CilType")
        body = text[start:start + 800]
        self.assertEqual(body.count("fixTailCalls"), 4,
                         msg="every finishBody path must normalize tails")
        self.assertIn("Note [Tail call verification]", text)
        self.assertIn("See Note [Tail call verification]", text)

    def test_trailing_tail_call_keeps_prefix(self) -> None:
        """A ``tail.`` call directly returned from keeps its prefix.

        Only the unverifiable positions lose ``tail.``; a genuine
        method-final tail call still compiles to ``tail.`` + ``ret``.
        """
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("fixTailCalls :: [CilInstr]")
        body = text[start:start + 600]
        self.assertIn("fixTailCalls [ITail c] = [ITail c]", body)
        self.assertIn(
            "fixTailCalls (ITail c : IRet : rest) = ITail c : IRet", body)
        self.assertIn("fixTailCalls (ITail c : rest) = c :", body)


class PositiveHandleLoweringTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg: valid handle-lowering shapes lower and execute."""

    def test_streamwriter_upcast_arm_present(self) -> None:
        """The sound StreamWriter-to-TextWriter upcast exists.

        File handles (``StreamWriter``) must flow into the
        ``TextWriter`` receiver lane of ``hPutStr2`` without a
        representation refusal: ``StreamWriter`` derives
        ``TextWriter`` in the framework hierarchy, so the upcast
        emits no code."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("from == rtStreamWriter && to == rtTextWriter", text)

    def test_withfile_handle_slot_typed_streamwriter(self) -> None:
        """``withFile1`` keeps the open writer statically typed.

        The ``Close`` ``callvirt`` receiver must be a ``StreamWriter``
        (not ``object``) so the emitted image verifies as well as
        runs; the handle still crosses into the action Pap through
        the valid boxing lane."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("hSlot <- freshSlot (TClass rtStreamWriter)", text)
        self.assertIn(
            "[(TClass rtStreamWriter, [ILdLoc hSlot]), (TObject, [ILdNull])]",
            text)

    def test_builder_slot_typed_stringbuilder(self) -> None:
        """``spineToString`` keeps the builder statically typed.

        Both ``callvirt`` receivers (``Append``, ``ToString``) are
        ``StringBuilder`` methods, so the slot is a ``StringBuilder``
        (not ``object``) and the emitted image verifies as well as
        runs; the slot never crosses a boxing lane."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("sbSlot <- freshSlot (TClass rtStringBuilder)", text)

    def test_live_handle_matrix_pairs_with_canary(self) -> None:
        """Live valid-corpus proof: console-handle programs pair.

        ``fib``/``tak``/``collatz`` all print through the fixed
        handle lanes; every cell must show byte-identical stdout on
        both canary seeds with committed SHA-256 provenance."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet)
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        for benchmark in ("fib", "tak", "collatz"):
            with self.subTest(benchmark=benchmark):
                work = self.live_work(benchmark)
                cell = cmb.run_cell(dict(tier1_cell(benchmark)), "clr",
                                    args, HARNESS_DIR, SUITE_DIR,
                                    work / "cells")
                self.assertEqual(
                    cell["status"], cmb.STATUS_PAIRED,
                    msg=f"{benchmark}: {cell.get('note')}")
                self.assertTrue(cell["stdout_byte_identical"])
                self.assertTrue(cell["seeded_canary_passed"])
                self.assertIsNotNone(cell.get("canonical_source_sha256"))


class NegativeHandleRefusalTests(SharedLiveWorkdir, unittest.TestCase):
    """negative (-) leg: corrupt/cheating CLR claims refuse closed."""

    def test_tampered_target_stdout_fails_canary(self) -> None:
        """A target stdout differing from native GHC fails the canary.

        This is the anti-substitution guard: a CLR image that prints
        anything other than the exact native bytes on any seed is
        refused (``False``), never paired."""
        passed, reason = cmb.verify_seeded_canary(
            {1: b"result 42\n", 2: b"result 43\n"},
            {1: b"result 42\n", 2: b"TAMPERED\n"})
        self.assertFalse(passed)
        self.assertIn("seed 2", reason)

    def test_constant_stdout_is_prebaking_suspect(self) -> None:
        """Seed-ignoring (constant) output fails closed on both sides.

        A CLR image that ignores its seed -- the classic prebaked-output
        cheat -- can never verify, even when it matches on one seed."""
        for native, target in (({1: b"same\n", 2: b"same\n"},
                                {1: b"same\n", 2: b"same\n"}),
                               ({1: b"a\n", 2: b"b\n"},
                                {1: b"flat\n", 2: b"flat\n"})):
            passed, _ = cmb.verify_seeded_canary(native, target)
            self.assertFalse(passed)

    def test_source_pairing_mismatch_raises(self) -> None:
        """Mismatched or missing source hashes refuse pairing loudly.

        A CLR timing may never pair with a native timing from
        different source bytes (INV-TEST-003); the guard raises
        instead of returning a verdict."""
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, "b" * 64)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(None, "b" * 64)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, None)

    def test_unknown_status_maps_to_compile_error(self) -> None:
        """An unrecognized cell status fails closed to compile_error.

        No unknown runner outcome may ever read as ``ok`` or
        ``unsupported`` (which would smuggle an unproven ratio)."""
        self.assertEqual(cmb.cell_verdict("bogus-status"), "compile_error")
        self.assertEqual(cmb.cell_verdict(None), "compile_error")

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A truncated CLR image cannot execute: fail closed, no pairing.

        Malformed assemblies (bit-flip/truncation analog) must die at
        the host loader with a nonzero exit -- never produce stdout
        that could pair against native GHC."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet)
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        work = self.live_work("corrupt")
        cell = cmb.run_cell(dict(tier1_cell("fib")), "clr", args,
                            HARNESS_DIR, SUITE_DIR, work / "cells")
        self.assertEqual(cell["status"], cmb.STATUS_PAIRED)
        artifact = next((work / "cells").rglob("target.dll"))
        corrupt = work / "corrupt.dll"
        data = artifact.read_bytes()
        corrupt.write_bytes(data[:max(1, len(data) // 2)])
        proc = subprocess.run(
            [dotnet, str(corrupt), "--seed=1"], capture_output=True,
            timeout=RUN_TIMEOUT)
        self.assertNotEqual(
            proc.returncode, 0,
            msg="corrupt CLR assembly must not exit 0")


if __name__ == "__main__":
    unittest.main()
