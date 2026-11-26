#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-SLICE6-TRIAD: Track #5 Slice 6 live JVM DAP session triad
(INV-QUAL-001..007).

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the DAP engine
check with the pinned GHC 9.14 oracle into ``/tmp/wo-b6-ghcd-slice6``
(removed afterwards) and pins the Slice 6 extension: a real end-to-end
live pause -> inspect (``stackTrace``/``variables``/``evaluate``) ->
``continue`` cycle driven over framed JSON-RPC against the real
``ghcd --dap`` executable over real stdin/stdout pipes, with the model
session state threaded live across requests (``setBreakpoints`` parks the
paused fiber, every inspector observes without forcing, stepping mutates
with journal cover, ``continue`` resumes read-only).

The frame/TSO snapshot vocabulary matches the JVM half cleanly: frame
``name``/``kind``/``provenance``/``line``/``endLine``/``callTarget``,
TSO ``label``/``mask``/``blockedOn``/``depth``/``demandDepth``/
``registers``, and heap peek renders are the same field names and shapes
as ``DapRuntimeGate.tsoStateOf`` / ``costCentreTraceOf`` /
``closureDescribe`` in ``jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java``.
While the JVM gate is disarmed the debug path costs zero machine
instructions (``isArmedFast`` constant-folds); the Haskell observers
never force a model thunk.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing live behaviours now report
  over stdio (``continue`` answers ``continued:true`` instead of
  ``method not found``, ``setBreakpoints`` parks thread ``fib-1`` so a
  later ``threads`` is no longer ``[]``, ``stackTrace`` renders the two
  live frames instead of ``unknown thread``, and ``--self-check``
  reports the new ``dap-engine-continue`` leg — pre-fix binaries fail
  every leg below). The engine check pins 20 new ``live-`` behaviours.
* positive (+): the full ordered pause -> inspect -> continue cycle over
  one framed pipe (``initialize`` capabilities with ``supportsStepBack``,
  empty ``threads`` pre-pause, VS Code-shaped ``setBreakpoints`` parking
  the fiber, ``threads``/``stackTrace``/``scopes``/``variables``/
  ``evaluate``/``tsoState``/``costTrace``/``inspectPaused`` renders with
  exact field shapes, shadow peek plus ``repl`` in-place force,
  ``stepIn`` push with ``stepBack`` restore, ``pause`` ack,
  ``disconnect`` teardown, UTF-8 byte-count framing end to end, and
  every batch reply in request order.
* negative (-): unknown threads/frames/references/expressions refuse
  fail-closed with ``success:false`` and the session survives, mistyped
  or missing arguments refuse deterministically (``bad threadId``,
  ``missing frameId``/``missing variablesReference``/
  ``missing expression``/``missing source``/``missing infoId``),
  corrupt bodies and unknown commands answer in-band, framing violations
  terminate after exactly one error envelope, unregistered GOT ids
  refuse, and every bad CLI shape is refused with usage and nonzero
  exit.
"""

from __future__ import annotations

import glob
import importlib.util
import json
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the live DAP engine plus
# its session seed, the unified CLI loop that threads the session, the
# engine check carrying the live pins, and the latency check whose tail
# hygiene ships in the same commit. The quality gate scopes to these
# files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "GhcdDapEngine.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdDapCheck.hs",
    GHCD / "GhcdLspCheck.hs",
)
OUT = Path("/tmp/wo-b6-ghcd-slice6")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

GHCD_FLAGS = STRICT_FLAGS + [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``live-`` pin the Slice 6 engine check (``dap``) must report.
# Pre-fix binaries never emit any of them.
LIVE_PINS = (
    "live-setbp-ok",
    "live-park-one-thread",
    "live-frames-count",
    "live-park-idempotent",
    "live-paused-session-shape",
    "live-continue-ok",
    "live-continue-shape",
    "live-continue-read-only",
    "live-continue-unknown-thread",
    "live-clear-ok",
    "live-clear-keeps-thread",
    "live-tso-mask",
    "live-eval-thunk",
    "live-eval-blackholed",
    "live-scopes-unknown-frame",
    "live-eval-unknown",
    "live-stepin-ok",
    "live-stepin-pushes",
    "live-stepback-ok",
    "live-stepback-restores",
)


def _find_ghc() -> str:
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _run(cmd, *, cwd=ROOT, timeout=900):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def _run_direct(cmd, *, cwd=ROOT, timeout=300, proc_input=None):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        input=proc_input,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


def _frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def _unframe(out: bytes) -> list[str]:
    """Split Content-Length-framed stdout into body strings in order."""
    bodies: list[str] = []
    i = 0
    while i < len(out):
        h_end = out.find(b"\r\n\r\n", i)
        if h_end < 0:
            raise AssertionError(
                "unframed trailing bytes: %r" % out[i:i + 200])
        hdr = out[i:h_end].decode("utf-8", "replace")
        match = re.search(r"Content-Length:\s*(\d+)", hdr,
                          re.IGNORECASE)
        if match is None:
            raise AssertionError("frame without Content-Length: %r" % hdr)
        n = int(match.group(1))
        bodies.append(out[h_end + 4:h_end + 4 + n].decode("utf-8"))
        i = h_end + 4 + n
    return bodies


# The full live pause -> inspect -> continue cycle over one framed pipe.
# Every reply must arrive in request order on the single stdout stream.
LIVE_BATCH = [
    {"seq": 1, "type": "request", "command": "initialize",
     "arguments": {}},
    {"seq": 2, "type": "request", "command": "threads"},
    {"seq": 3, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Live.hs"},
                   "breakpoints": [{"line": 9}, {"line": 20}]}},
    {"seq": 4, "type": "request", "command": "threads"},
    {"seq": 5, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 1}},
    {"seq": 6, "type": "request", "command": "scopes",
     "arguments": {"threadId": 1, "frameId": 1}},
    {"seq": 7, "type": "request", "command": "variables",
     "arguments": {"variablesReference": 1001}},
    {"seq": 8, "type": "request", "command": "variables",
     "arguments": {"variablesReference": 1501}},
    {"seq": 9, "type": "request", "command": "variables",
     "arguments": {"variablesReference": 11}},
    {"seq": 10, "type": "request", "command": "variables",
     "arguments": {"variablesReference": 13}},
    {"seq": 11, "type": "request", "command": "evaluate",
     "arguments": {"expression": "Main.x", "threadId": 1}},
    {"seq": 12, "type": "request", "command": "evaluate",
     "arguments": {"expression": "Main.y", "threadId": 1}},
    {"seq": 13, "type": "request", "command": "evaluate",
     "arguments": {"expression": "Main.y", "threadId": 1,
                   "context": "repl"}},
    {"seq": 14, "type": "request", "command": "evaluate",
     "arguments": {"expression": "writeMutVar# mv 1", "threadId": 1}},
    {"seq": 15, "type": "request", "command": "tsoState",
     "arguments": {"threadId": 1}},
    {"seq": 16, "type": "request", "command": "costTrace",
     "arguments": {"threadId": 1}},
    {"seq": 17, "type": "request", "command": "inspectPaused",
     "arguments": {"threadId": 1}},
    {"seq": 18, "type": "request", "command": "pause",
     "arguments": {"threadId": 1}},
    {"seq": 19, "type": "request", "command": "continue",
     "arguments": {"threadId": 1}},
    {"seq": 20, "type": "request", "command": "stepIn",
     "arguments": {"threadId": 1}},
    {"seq": 21, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 1}},
    {"seq": 22, "type": "request", "command": "stepBack"},
    {"seq": 23, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 1}},
    {"seq": 24, "type": "request", "command": "disconnect"},
    {"seq": 25, "type": "request", "command": "threads"},
]

# Fail-closed probes: every one refuses in-band and the session survives
# (the closing setBreakpoints/threads pair re-parks and reports live).
NEGATIVE_BATCH = [
    {"seq": 101, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 99}},
    {"seq": 102, "type": "request", "command": "scopes",
     "arguments": {"threadId": 1, "frameId": 99}},
    {"seq": 103, "type": "request", "command": "variables",
     "arguments": {"variablesReference": 999999}},
    {"seq": 104, "type": "request", "command": "evaluate",
     "arguments": {"expression": "Nope.nope", "threadId": 1}},
    {"seq": 105, "type": "request", "command": "continue",
     "arguments": {"threadId": 99}},
    {"seq": 106, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": "one"}},
    {"seq": 107, "type": "request", "command": "scopes",
     "arguments": {"threadId": 1}},
    {"seq": 108, "type": "request", "command": "variables",
     "arguments": {}},
    {"seq": 109, "type": "request", "command": "evaluate",
     "arguments": {"threadId": 1}},
    {"seq": 110, "type": "request", "command": "setBreakpoints",
     "arguments": {"breakpoints": [{"line": 9}]}},
    {"seq": 111, "type": "request", "command": "toggleBreakpoint",
     "arguments": {}},
    {"seq": 112, "type": "request", "command": "toggleBreakpoint",
     "arguments": {"infoId": 999999}},
    {"seq": 113, "type": "request", "command": "bogus"},
    {"seq": 114, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 1, "frameId": "x"}},
    {"seq": 115, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Live.hs"},
                   "breakpoints": [{"line": 9}]}},
    {"seq": 116, "type": "request", "command": "threads"},
    {"seq": 117, "type": "request", "command": "evaluate",
     "arguments": {"expression": "Nope.nope", "threadId": 1}},
    {"seq": 118, "type": "request", "command": "scopes",
     "arguments": {"threadId": 1, "frameId": 99}},
    {"seq": 119, "type": "request", "command": "threads"},
]


class GhcdSlice6TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        OUT.mkdir(parents=True, exist_ok=True)
        libdir = subprocess.run(
            [cls.ghc, "--print-libdir"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=60,
        )
        lib_target = libdir.stdout.decode("utf-8", "replace").strip()
        lib_link = OUT / "lib"
        if lib_link.is_symlink() or lib_link.exists():
            lib_link.unlink()
        lib_link.symlink_to(lib_target)
        BIN.mkdir(parents=True, exist_ok=True)
        builds = [
            (
                "ghcd",
                GHCD_FLAGS
                + ["--make", "native-hs/ghcd/GhcdMain.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/got-info-table",
                   "-outputdir", str(OUT / "ghcd-obj"),
                   "-o", str(BIN / "ghcd")],
                900,
            ),
            (
                "dap-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdDapCheck.hs",
                   "-inative-hs/ghcd", "-inative-hs/got-info-table",
                   "-outputdir", str(OUT / "dap-obj"),
                   "-o", str(BIN / "dap-check")],
                600,
            ),
        ]
        for label, args, timeout in builds:
            proc = _run([cls.ghc] + args, timeout=timeout)
            if proc.returncode != 0:
                raise AssertionError(
                    f"build {label} failed:\n"
                    + proc.stdout.decode("utf-8", "replace")[-4000:]
                )
        dap = _run([str(BIN / "dap-check")], timeout=300)
        cls.outputs = {
            "dap": (dap.returncode,
                    dap.stdout.decode("utf-8", "replace")),
        }
        cls.live = cls.run_dap(
            b"".join(_frame(json.dumps(obj).encode("utf-8"))
                      for obj in LIVE_BATCH))
        cls.negative = cls.run_dap(
            b"".join(_frame(json.dumps(obj).encode("utf-8"))
                      for obj in NEGATIVE_BATCH))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def ghcd(cls) -> str:
        return str(BIN / "ghcd")

    @classmethod
    def run_dap(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--dap"], proc_input=payload,
                           timeout=120)
        bodies = _unframe(proc.stdout) if proc.stdout else []
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                [json.loads(b) for b in bodies])

    # -- regression leg -------------------------------------------------
    #
    # Pre-fix binaries thread no session: ``continue`` reports ``method
    # not found``, ``setBreakpoints`` parks nothing (``threads`` stays
    # ``[]``), and every inspector reports ``unknown thread``.

    def test_regression_continue_answers_live(self) -> None:
        """``continue`` resumes the parked fiber instead of refusing."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        cont = bodies[18]
        self.assertTrue(cont["success"], msg=cont)
        self.assertEqual(cont["body"],
                         {"continued": True, "threadId": 1})

    def test_regression_setbp_parks_thread(self) -> None:
        """``setBreakpoints`` parks the live fiber for later inspectors."""
        _, _, bodies = self.live
        pre, parked = bodies[1], bodies[3]
        self.assertEqual(pre["body"], {"threads": []})
        self.assertEqual(parked["body"],
                         {"threads": [{"id": 1, "name": "fib-1",
                                       "mask": "Unmasked"}]})

    def test_regression_stacktrace_live_frames(self) -> None:
        """``stackTrace`` renders the two live frames with provenance."""
        _, _, bodies = self.live
        stack = bodies[4]
        self.assertTrue(stack["success"], msg=stack)
        frames = stack["body"]["stackFrames"]
        self.assertEqual(stack["body"]["totalFrames"], 2)
        self.assertEqual([f["id"] for f in frames], [1, 2])
        self.assertEqual(frames[0]["name"], "main")
        self.assertEqual(frames[0]["kind"], "ActiveFrame")
        self.assertEqual(frames[0]["provenance"],
                         "Main.main (Main.hs:1:1)")
        self.assertEqual(
            (frames[0]["line"], frames[0]["endLine"],
             frames[0]["callTarget"]),
            (9, 20, "strictAdd"))
        self.assertEqual(frames[1]["name"], "strictAdd")
        self.assertIsNone(frames[1]["callTarget"])

    def test_regression_evaluate_and_variables_live(self) -> None:
        """``evaluate`` peeks without forcing over the parked fiber."""
        _, _, bodies = self.live
        thunk, blackholed = bodies[10], bodies[11]
        self.assertEqual(thunk["body"],
                         {"result": "<thunk: Main.x +env(1W,2R)>",
                          "type": "thunk"})
        self.assertEqual(blackholed["body"],
                         {"result": "<blackholed by paused Fiber #1>",
                          "type": "thunk"})

    def test_regression_engine_live_pins(self) -> None:
        """All 20 Slice 6 ``live-`` engine pins report (absent pre-fix)."""
        code, text = self.outputs["dap"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in LIVE_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"dap-check missing {pin}")

    def test_regression_selfcheck_continue_leg(self) -> None:
        """``--self-check`` reports the live park/continue leg."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check dap-engine-continue: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    # -- positive (+) leg ----------------------------------------------

    def test_positive_initialize_capabilities(self) -> None:
        """``initialize`` advertises the live-session capabilities."""
        _, _, bodies = self.live
        init = bodies[0]
        self.assertTrue(init["success"], msg=init)
        self.assertEqual(init["body"]["capabilities"],
                         {"supportsStepBack": True,
                          "supportsEvaluateForHovers": True})

    def test_positive_scopes_and_variables_scheme(self) -> None:
        """Scopes publish the Locals/Registers reference scheme."""
        _, _, bodies = self.live
        scopes = bodies[5]
        self.assertEqual(
            scopes["body"]["scopes"],
            [{"name": "Locals", "variablesReference": 1001},
             {"name": "Registers", "variablesReference": 1501}])
        locals_vars = bodies[6]["body"]["variables"]
        self.assertEqual(len(locals_vars), 5)
        names = [v["name"] for v in locals_vars]
        self.assertEqual(names,
                         ["name", "kind", "provenance", "line",
                          "callTarget"])
        regs = bodies[7]["body"]["variables"]
        self.assertEqual([(v["name"], v["value"]) for v in regs],
                         [("r0", "Main.x"), ("w0", "42")])
        thunk_vars = bodies[8]["body"]["variables"]
        self.assertEqual(
            [(v["name"], v["value"]) for v in thunk_vars],
            [("name", "Main.x"), ("envWords", "1"),
             ("envRefs", "2")])
        con_vars = bodies[9]["body"]["variables"]
        self.assertEqual(len(con_vars), 3)
        self.assertEqual(con_vars[0]["name"], "con")

    def test_positive_repl_force_and_fence(self) -> None:
        """A ``repl`` context forces in place; effectful watches fence."""
        _, _, bodies = self.live
        forced, fence = bodies[12], bodies[13]
        self.assertEqual(forced["body"],
                         {"result": "<forced in place on Fiber #1>",
                          "type": "forced"})
        self.assertEqual(fence["body"]["type"], "fence")
        self.assertIn("writeMutVar#", fence["body"]["result"])

    def test_positive_tso_cost_inspect_parity(self) -> None:
        """TSO/cost/inspect renders use the JVM gate vocabulary."""
        _, _, bodies = self.live
        tso = bodies[14]["body"]
        self.assertEqual(
            (tso["thread"], tso["label"], tso["mask"],
             tso["blockedOn"], tso["depth"], tso["demandDepth"]),
            (1, "fib-1", "Unmasked", None, 2, 1))
        self.assertEqual(
            [r["name"] for r in tso["registers"]], ["r0", "w0"])
        cost = bodies[15]["body"]
        self.assertEqual(cost["thread"], 1)
        self.assertEqual(cost["costCentres"],
                         ["Main.main (Main.hs:1:1)",
                          "Main.strictAdd (Main.hs:9:3)"])
        self.assertEqual(cost["current"], "Main.main (Main.hs:1:1)")
        self.assertEqual(cost["evalTrace"]["demandChain"], [11])
        insp = bodies[16]["body"]
        self.assertEqual(insp["thread"], 1)
        self.assertEqual(len(insp["frames"]), 2)
        self.assertEqual(len(insp["bindings"]), 10)
        self.assertEqual(insp["closures"],
                         [{"id": 11,
                           "rendered": "<thunk: Main.x +env(1W,2R)>"}])
        self.assertEqual(len(insp["costTrace"]["costCentres"]), 2)

    def test_positive_step_cycle_and_teardown(self) -> None:
        """``pause`` acks, ``stepIn`` pushes, ``stepBack`` restores."""
        _, _, bodies = self.live
        self.assertEqual(bodies[17]["body"], {"paused": True})
        self.assertEqual(bodies[19]["body"], {"stepped": True})
        self.assertEqual(bodies[20]["body"]["totalFrames"], 3)
        self.assertEqual(bodies[21]["body"], {"restored": True})
        self.assertEqual(bodies[22]["body"]["totalFrames"], 2)
        self.assertEqual(bodies[23]["body"], {"disconnected": True})
        self.assertEqual(bodies[24]["body"], {"threads": []})

    def test_positive_replies_in_order(self) -> None:
        """Every batch reply arrives in request order on one pipe."""
        _, _, bodies = self.live
        self.assertEqual(len(bodies), len(LIVE_BATCH))
        _, _, neg = self.negative
        self.assertEqual(len(neg), len(NEGATIVE_BATCH))

    def test_positive_utf8_framing_end_to_end(self) -> None:
        """A multibyte body round-trips with byte-count framing."""
        em_dash = "—"
        payload = b"".join([
            _frame(json.dumps(
                {"command": "setBreakpoints",
                 "arguments": {"source": "Live.hs",
                               "breakpoints": [{"line": 9}]}}).encode(
                                   "utf-8")),
            _frame(json.dumps(
                {"command": "evaluate",
                 "arguments": {"expression": "Main.x " + em_dash,
                               "threadId": 1}}).encode("utf-8")),
            _frame(b'{"command":"threads"}'),
        ])
        code, err, bodies = self.run_dap(payload)
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), 3)
        self.assertTrue(bodies[0]["success"])
        self.assertFalse(bodies[1]["success"])
        self.assertIn("cannot resolve", bodies[1]["message"])
        self.assertTrue(bodies[2]["success"])

    # -- negative (-) leg ----------------------------------------------

    def test_negative_unknown_threads_frames_refs(self) -> None:
        """Unknown threads, frames, references, and watches refuse."""
        _, _, bodies = self.negative
        for idx in (0, 1, 2, 3, 4):
            self.assertFalse(bodies[idx]["success"],
                             msg=bodies[idx])
        self.assertEqual(bodies[0]["message"], "unknown thread 99")
        # Thread validation precedes frame and watch validation: thread 1
        # is not parked yet on this fresh session.
        self.assertEqual(bodies[1]["message"], "unknown thread 1")
        self.assertEqual(bodies[2]["message"],
                         "unknown variablesReference 999999")
        self.assertEqual(bodies[3]["message"], "unknown thread 1")
        self.assertEqual(bodies[4]["message"], "unknown thread 99")
        # Once parked, an unresolvable watch and an out-of-range frame
        # refuse with their own stable messages.
        self.assertFalse(bodies[16]["success"])
        self.assertIn("cannot resolve", bodies[16]["message"])
        self.assertEqual(bodies[17]["message"], "unknown frame 99")
        self.assertFalse(bodies[17]["success"])

    def test_negative_mistyped_and_missing_args(self) -> None:
        """Mistyped or missing arguments refuse deterministically."""
        _, _, bodies = self.negative
        self.assertEqual(bodies[5]["message"], "bad threadId")
        self.assertEqual(bodies[6]["message"], "missing frameId")
        self.assertEqual(bodies[7]["message"],
                         "missing variablesReference")
        self.assertEqual(bodies[8]["message"], "missing expression")
        self.assertEqual(bodies[9]["message"], "missing source")
        self.assertEqual(bodies[10]["message"], "missing infoId")
        self.assertIn("unknown info id", bodies[11]["message"])
        self.assertFalse(bodies[12]["success"])
        self.assertFalse(bodies[13]["success"])
        self.assertEqual(bodies[13]["message"], "unknown thread 1")
        for idx in range(5, 14):
            self.assertFalse(bodies[idx]["success"],
                             msg=bodies[idx])

    def test_negative_session_survives_refusals(self) -> None:
        """The session answers live after a run of refusals."""
        _, _, bodies = self.negative
        parked, threads = bodies[14], bodies[15]
        self.assertTrue(parked["success"], msg=parked)
        self.assertEqual(threads["body"],
                         {"threads": [{"id": 1, "name": "fib-1",
                                       "mask": "Unmasked"}]})

    def test_negative_dap_malformed_fail_closed(self) -> None:
        """Garbage bodies and unknown commands answer in-band."""
        payload = b"".join([
            _frame(b"{{{garbage"),
            _frame(b'{"command":"bogus"}'),
            _frame(b'{"command":"threads"}'),
        ])
        code, err, bodies = self.run_dap(payload)
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), 3)
        parse_err, unknown, threads = bodies
        self.assertFalse(parse_err["success"])
        self.assertFalse(unknown["success"])
        self.assertTrue(threads["success"])
        self.assertEqual(threads["body"], {"threads": []})

    def test_negative_dap_framing_violations_terminate(self) -> None:
        """A header without ``Content-Length`` (or a short body) emits
        exactly one error envelope and terminates."""
        code, _, bodies = self.run_dap(
            b"Content-Length: abc\r\n\r\n"
            + _frame(b'{"command":"threads"}'))
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 1)
        self.assertFalse(bodies[0]["success"])
        code, _, bodies = self.run_dap(b"Content-Length: 100\r\n\r\nshort")
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 1)
        self.assertFalse(bodies[0]["success"])

    def test_negative_cli_refusals(self) -> None:
        """Every bad CLI shape is refused with usage and nonzero exit."""
        for args in (["--lsp", "--dap"], ["--seed", "x"],
                     ["--mcp", "--seed"], ["--mcp", "extra"], [],
                     ["--version", "x"], ["--bogus"]):
            proc = _run_direct([self.ghcd()] + args, proc_input=b"",
                               timeout=60)
            self.assertNotEqual(proc.returncode, 0, msg=str(args))
            err = proc.stderr.decode("utf-8", "replace")
            self.assertIn("usage: ghcd", err, msg=str(args))
            self.assertEqual(proc.stdout.decode("utf-8", "replace"), "")

    # -- quality gate ----------------------------------------------------

    def test_lint_quality_clean(self) -> None:
        """The owned subject files are lint-clean under the per-file
        rules (same owned-rule scope as the sibling gates;
        ``note-dangling`` stays with the tree-wide gate by design).
        """
        spec = importlib.util.spec_from_file_location(
            "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
        lint = importlib.util.module_from_spec(spec)
        sys.modules["lint_ghc_quality"] = lint
        spec.loader.exec_module(lint)
        findings, _ = lint.lint_roots(GHCD_SUBJECTS)
        owned = [
            item for item in findings
            if item["rule"] in ("partial", "catchall", "flags",
                               "note-duplicate", "synthetic-kernel-emitter")
        ]
        self.assertEqual(owned, [], msg="subject lint findings: %r" % (owned,))


if __name__ == "__main__":
    unittest.main()
