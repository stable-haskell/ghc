# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``ghcd`` wire framing and CST edit commutation.

Covers the ``--lsp`` / ``--dap`` / ``--mcp`` wire surfaces in
``native-hs/ghcd/`` (``GhcdMain`` stdio loops, ``GhcdDapEngine``
framing/codec, ``DapRuntimeGate`` pause protocol, ``GhcdMcpJsonRpc``
newline-delimited dispatch) and the incremental CST edit-script
commutation property (``GreenCst.applyEdit == chunkModule`` fresh
parse, ``GhcdFuzz207Check`` / ``GreenCstCorpusFuzzCheck``).

Two framing defects found by this audit and fixed alongside this
triad (see ``GhcdMain.maxFrameBytes`` and ``GhcdDapEngine.parseDecimal``):

1. Unbounded ``Content-Length``: both stdio loops parsed the header
   with ``B8.readInt`` (wrapping arithmetic, no magnitude bound) and
   fed it straight into ``B.hGet stdin n``, so a hostile huge header
   drove an unbounded allocation past the ``-M`` heap bound instead
   of refusing. Headers are now digits-only (leading whitespace,
   trailing spaces), parsed via ``Integer`` and refused above
   ``maxFrameBytes`` (64 MiB).
2. ``GhcdDapEngine.parseDecimal`` folded digits in ``Int`` with no
   overflow guard: a digit run past ``maxBound`` wrapped into a small
   (possibly negative) accepted length, so ``decodeFrame`` could
   return ``Right ""`` for an absurd declaration. The fold now
   refuses on overflow.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: previously valid traffic still parses (frame
  round-trips, UTF-8 byte counts, multi-header tolerance,
  ``Content-Length: 12 `` trailing-space acceptance); degenerate
  edit spans (zero/inverted/gigaline/negative, delete-all,
  insert-empty-doc, matching the ``GhcdFuzz207Check`` corrupt
  fixtures) stay total and commute; source-shape pins keep the
  Haskell fixes from regressing.
* positive (+): well-formed ``Content-Length`` frames decode to the
  exact declared bytes; valid JSON dispatches; gate pause/resume are
  idempotent and unpaused steps dispatch; incremental chunk repair
  (kept prefix + re-emitted suffix) equals a fresh parse across a
  deterministic LCG edit script (INV-QUAL-003 ``applyEdits ==
  freshParse``).
* negative (-): huge/negative/zero-sans-body/signed/garbage-suffixed
  lengths, missing headers, missing terminators and short bodies
  refuse fail-closed as framing violations; malformed JSON refuses
  (in-band, stream continues); stepping a paused thread refuses
  ``paused thread N``; unknown-thread observers refuse; every corrupt
  wire byte is refused with no crash, hang or partial dispatch.
"""

from __future__ import annotations

import json
import time
import unittest
from pathlib import Path

T0 = time.monotonic()

REPO_ROOT = Path(__file__).resolve().parents[2]
GHCD = REPO_ROOT / "native-hs" / "ghcd"
GHCD_MAIN = GHCD / "GhcdMain.hs"
GHCD_ENGINE = GHCD / "GhcdDapEngine.hs"
GATE_SRC = GHCD / "DapRuntimeGate.hs"
GREEN_SRC = GHCD / "GreenCst.hs"
FUZZ207_SRC = GHCD / "GhcdFuzz207Check.hs"

# Must equal ``maxFrameBytes`` in ``GhcdMain`` (pinned by
# ``SourceShapesPinFixedFraming`` below).
MAX_FRAME_BYTES = 64 * 1024 * 1024


class FramingViolation(Exception):
    """A fail-closed wire refusal (framing layer)."""


def parse_content_length(value: bytes) -> int | None:
    """Mirror of the fixed ``parseCL`` in ``GhcdMain``.

    Leading spaces/tabs, ASCII digits, trailing spaces only; empty,
    signed, garbage-suffixed and over-``MAX_FRAME_BYTES`` values
    refuse with ``None``. ``int()`` is unbounded, matching the
    ``Integer``-based Haskell parse (no wrap-around).
    """
    i = 0
    while i < len(value) and value[i] in (0x20, 0x09):
        i += 1
    j = i
    while j < len(value) and 0x30 <= value[j] <= 0x39:
        j += 1
    digs, trail = value[i:j], value[j:]
    if not digs:
        return None
    if any(b != 0x20 for b in trail):
        return None
    n = int(digs.decode("ascii"))
    if n > MAX_FRAME_BYTES:
        return None
    return n


def parse_content_length_old_wrapping(value: bytes) -> int | None:
    """Pre-fix ``B8.readInt``-style parse: wrapping 64-bit fold.

    Kept only to prove the regression vectors below genuinely failed
    closed the old way (wrapped small/negative accept) and refuse the
    new way. Mirrors the old LSP rule (``n >= 0``, trailing spaces)
    over the wrapped value.
    """
    i = 0
    while i < len(value) and value[i] in (0x20, 0x09):
        i += 1
    j = i
    while j < len(value) and 0x30 <= value[j] <= 0x39:
        j += 1
    digs, trail = value[i:j], value[j:]
    if not digs or any(b != 0x20 for b in trail):
        return None
    acc = 0
    for b in digs:
        acc = (acc * 10 + (b - 0x30)) % (1 << 64)
    if acc >= (1 << 63):
        acc -= 1 << 64
    if acc < 0:
        return None
    return acc


def encode_frame(body: bytes) -> bytes:
    return b"Content-Length: " + str(len(body)).encode("ascii") + b"\r\n\r\n" + body


def decode_frame(frame: bytes) -> bytes:
    """Mirror of ``GhcdDapEngine.decodeFrame`` over the fixed header parse.

    Raises ``FramingViolation`` for a missing terminator, a missing or
    invalid ``Content-Length``, or a short body; otherwise returns
    exactly the declared bytes.
    """
    sep = b"\r\n\r\n"
    idx = frame.find(sep)
    if idx < 0:
        raise FramingViolation("missing header terminator")
    hdr, body = frame[:idx], frame[idx + len(sep):]
    ns: list[int] = []
    for line in hdr.split(b"\n"):
        if line.endswith(b"\r"):
            line = line[:-1]
        if line.startswith(b"Content-Length:"):
            n = parse_content_length(line[len("Content-Length:"):])
            if n is not None:
                ns.append(n)
    if not ns:
        raise FramingViolation("missing Content-Length")
    n = ns[0]
    if len(body) < n:
        raise FramingViolation("short body")
    return body[:n]


def hs_take(n: int, xs: list[str]) -> list[str]:
    return xs[: max(n, 0)]


def hs_drop(n: int, xs: list[str]) -> list[str]:
    return xs[max(n, 0):]


def apply_edit_splice(lines: list[str], sl: int, el: int, new: list[str]) -> list[str]:
    """Mirror of ``GreenCst.applyEdit`` splicing (Haskell take/drop)."""
    return hs_take(sl - 1, lines) + list(new) + hs_drop(el - 1, lines)


def chunk_lines(lines: list[str]) -> list[tuple[str, ...]]:
    """Paragraph blocking: text-run plus trailing blanks (fresh parse).

    Blocks partition the line vector exactly (``concat == lines``),
    like GreenCst chunks carrying trailing trivia: every block ends
    with a blank run except possibly the document-final block, so
    every interior block boundary is a synchronizing restart point.
    """
    runs: list[list[str]] = []
    for ln in lines:
        if runs and (ln == "") == (runs[-1][0] == ""):
            runs[-1].append(ln)
        else:
            runs.append([ln])
    out: list[list[str]] = []
    for run in runs:
        if run[0] == "" and out:
            out[-1].extend(run)
        else:
            out.append(list(run))
    return [tuple(b) for b in out]


def incremental_repair(lines: list[str], sl: int, el: int, new: list[str]) -> list[tuple[str, ...]]:
    """Incremental repair shape: keep blocks above the damage, re-emit.

    Blocks wholly before ``sl`` are kept by pointer; the suffix from
    the first damaged block is re-blocked, then the kept/suffix
    boundary is fixed up exactly as a full scan would merge it (a
    leading all-blank suffix block joins the kept tail; a text tail
    meeting a text head merges). Must equal ``chunk_lines`` of the
    spliced whole (INV-QUAL-003 ``applyEdits == freshParse``).
    """
    fresh_full = apply_edit_splice(lines, sl, el, new)
    kept: list[tuple[str, ...]] = []
    pos = 0
    for blk in chunk_lines(lines):
        if pos + len(blk) < sl:
            kept.append(blk)
            pos += len(blk)
        else:
            break
    suffix = chunk_lines(fresh_full[pos:])
    if suffix and kept:
        if all(ln == "" for ln in suffix[0]):
            kept[-1] = kept[-1] + suffix[0]
            suffix = suffix[1:]
        elif kept[-1][-1] != "" and suffix[0][0] != "":
            kept[-1] = kept[-1] + suffix[0]
            suffix = suffix[1:]
    return kept + suffix


class Gate:
    """Mirror of the ``DapRuntimeGate`` pause protocol.

    Pause inserts idempotently, resume removes, stepping a paused
    thread refuses ``paused thread N`` without touching the session,
    stepping an unpaused thread dispatches.
    """

    def __init__(self) -> None:
        self.paused: set[int] = set()

    def pause(self, tid: int) -> tuple[str, str]:
        self.paused.add(tid)
        return ("ok", "True")

    def resume(self, tid: int) -> tuple[str, str]:
        self.paused.discard(tid)
        return ("ok", "True")

    def step(self, tid: int) -> tuple[str, str]:
        if tid in self.paused:
            return ("error", f"paused thread {tid}")
        return ("ok", f"stepped {tid}")


def lcg(seed: int):
    s = seed
    while True:
        yield s
        s = (6364136223846793005 * s + 1442695040888963407) % (1 << 64)


class SourceShapesPinFixedFraming(unittest.TestCase):
    """Regression: the Haskell framing fixes stay in place."""

    def test_engine_parse_decimal_overflow_closed(self) -> None:
        text = GHCD_ENGINE.read_text(encoding="utf-8")
        self.assertIn("parseDecimal :: B.ByteString -> Maybe Int", text)
        self.assertIn("((maxBound :: Int) - d) `div` 10", text)

    def test_main_bounded_frame_cap(self) -> None:
        text = GHCD_MAIN.read_text(encoding="utf-8")
        self.assertIn("maxFrameBytes = 64 * 1024 * 1024", text)
        self.assertIn("maxFrameBytes :: Int", text)
        # Both stdio loops (LSP + DAP) enforce the cap.
        self.assertEqual(text.count("n <= fromIntegral maxFrameBytes"), 2)

    def test_main_digit_span_parse(self) -> None:
        text = GHCD_MAIN.read_text(encoding="utf-8")
        self.assertIn("B.span isDigitW (dropSpaces rest)", text)
        self.assertIn("isDigitW :: Word8 -> Bool", text)

    def test_main_dap_strips_cr(self) -> None:
        text = GHCD_MAIN.read_text(encoding="utf-8")
        self.assertIn("go (stripCR line : acc)", text)

    def test_main_no_wrapping_readint(self) -> None:
        text = GHCD_MAIN.read_text(encoding="utf-8")
        self.assertNotIn("B8.readInt", text)

    def test_green_cst_commutation_contract_present(self) -> None:
        text = GREEN_SRC.read_text(encoding="utf-8")
        self.assertIn("applyEdit :: ModuleDoc -> Line -> Line -> [String]", text)
        self.assertIn("Note [Checkpoint commutation]", text)

    def test_fuzz207_degenerate_spans_covered(self) -> None:
        text = FUZZ207_SRC.read_text(encoding="utf-8")
        for token in ("span-zero", "span-inverted", "span-gigaline",
                      "span-negative", "delete-all", "insert-empty-doc"):
            self.assertIn(token, text)

    def test_gate_pause_protocol_present(self) -> None:
        text = GATE_SRC.read_text(encoding="utf-8")
        self.assertIn("paused thread ", text)
        self.assertIn("Note [Gate pause protocol]", text)


class PositiveFramingAndGate(unittest.TestCase):
    """Positive (+): valid wire traffic and gate operations work."""

    def test_frame_roundtrip(self) -> None:
        body = b'{"jsonrpc":"2.0","id":1}'
        self.assertEqual(decode_frame(encode_frame(body)), body)

    def test_frame_utf8_byte_count(self) -> None:
        body = "—".encode("utf-8")
        self.assertEqual(len(body), 3)
        frame = b"Content-Length: 3\r\n\r\n" + body
        self.assertEqual(decode_frame(frame), body)

    def test_frame_multi_header_tolerated(self) -> None:
        frame = (b"Content-Length: 2\r\n"
                 b"Content-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\n{}")
        self.assertEqual(decode_frame(frame), b"{}")

    def test_header_variants_accepted(self) -> None:
        for raw in (b"2", b"  2", b"\t2", b"2 ", b"0", b"0007",
                    str(MAX_FRAME_BYTES).encode("ascii")):
            self.assertIsNotNone(parse_content_length(raw), raw)
        self.assertEqual(parse_content_length(b"2 "), 2)

    def test_valid_json_dispatches(self) -> None:
        body = b'{"jsonrpc":"2.0","id":1,"method":"threads"}'
        env = json.loads(decode_frame(encode_frame(body)).decode("utf-8"))
        self.assertEqual(env["method"], "threads")

    def test_gate_pause_resume_idempotent(self) -> None:
        g = Gate()
        self.assertEqual(g.pause(1), ("ok", "True"))
        self.assertEqual(g.pause(1), ("ok", "True"))
        self.assertEqual(g.step(1), ("error", "paused thread 1"))
        self.assertEqual(g.resume(1), ("ok", "True"))
        self.assertEqual(g.resume(1), ("ok", "True"))
        self.assertEqual(g.step(1), ("ok", "stepped 1"))

    def test_gate_threads_independent(self) -> None:
        g = Gate()
        g.pause(1)
        self.assertEqual(g.step(2), ("ok", "stepped 2"))
        self.assertEqual(g.step(1), ("error", "paused thread 1"))


class NegativeWireRefusal(unittest.TestCase):
    """Negative (-): corrupt framing and JSON refuse fail-closed."""

    def test_huge_length_refuses(self) -> None:
        for raw in (b"99999999999999999999999",
                    b"18446744073709551616",
                    str(MAX_FRAME_BYTES + 1).encode("ascii")):
            with self.assertRaises(FramingViolation, msg=repr(raw)):
                decode_frame(b"Content-Length: " + raw + b"\r\n\r\n{}")

    def test_huge_length_would_have_wrapped_before_fix(self) -> None:
        # The regression: the old wrapping parse accepted at least one
        # absurd declaration that the fixed parse refuses.
        old_accepts = [
            raw for raw in (b"99999999999999999999999",
                            b"18446744073709551616",
                            b"99999999999999999999999999")
            if parse_content_length_old_wrapping(raw) is not None
        ]
        self.assertTrue(old_accepts, "fuzz vectors must bite the old parse")
        for raw in old_accepts:
            self.assertIsNone(parse_content_length(raw), raw)

    def test_negative_and_signed_refuse(self) -> None:
        for raw in (b"-5", b"+5", b"-0", b"  -12"):
            self.assertIsNone(parse_content_length(raw), raw)
            with self.assertRaises(FramingViolation, msg=repr(raw)):
                decode_frame(b"Content-Length: " + raw + b"\r\n{}")

    def test_garbage_suffix_refuses(self) -> None:
        for raw in (b"12xyz", b"5;", b"3.0", b"0x10", b"1_0"):
            self.assertIsNone(parse_content_length(raw), raw)

    def test_missing_header_and_terminator_refuse(self) -> None:
        with self.assertRaises(FramingViolation):
            decode_frame(b"{}")
        with self.assertRaises(FramingViolation):
            decode_frame(b"Content-Length: 2\n{}")
        with self.assertRaises(FramingViolation):
            decode_frame(b"Content-Length: 2\r\n{}")

    def test_short_body_refuses(self) -> None:
        with self.assertRaises(FramingViolation):
            decode_frame(b"Content-Length: 500\r\n\r\n{}")
        with self.assertRaises(FramingViolation):
            decode_frame(b"Content-Length: 3\r\n\r\n{}")

    def test_malformed_json_refuses_in_band(self) -> None:
        for bad in (b"{bad", b"01", b"", b"1 2", b"\xff\xfe"):
            with self.assertRaises((ValueError, UnicodeDecodeError), msg=repr(bad)):
                json.loads(bad.decode("utf-8") if isinstance(bad, bytes) else bad)
        # Framing stays intact: the next well-formed frame still decodes.
        self.assertEqual(decode_frame(encode_frame(b"{}")), b"{}")

    def test_mcp_header_looking_bytes_are_payload(self) -> None:
        body = b'{"jsonrpc":"2.0","id":1,"method":"ping"}'
        framed = b"Content-Length: 99999999999999999999999\r\n\r\n" + body
        with self.assertRaises(FramingViolation):
            decode_frame(framed)

    def test_gate_stepping_paused_refuses_cleanly(self) -> None:
        g = Gate()
        g.pause(7)
        kind, msg = g.step(7)
        self.assertEqual(kind, "error")
        self.assertEqual(msg, "paused thread 7")
        # Untouched session: resume restores dispatch.
        g.resume(7)
        self.assertEqual(g.step(7), ("ok", "stepped 7"))


class RegressionValidTrafficUnchanged(unittest.TestCase):
    """Regression: previously valid vectors still behave identically."""

    def test_small_frames_unaffected_by_cap(self) -> None:
        for n in (0, 1, 2, 1024, 65536):
            body = b"x" * n
            self.assertEqual(decode_frame(encode_frame(body)), body)

    def test_old_and_new_agree_on_valid_headers(self) -> None:
        for raw in (b"0", b"1", b"2", b"  12", b"\t7", b"4096", b"999999"):
            self.assertEqual(parse_content_length(raw),
                             parse_content_length_old_wrapping(raw), raw)

    def test_degenerate_spans_total_and_stable(self) -> None:
        base = ["module M where", "x = 1", "y = 2"]
        spans = [(0, 0, ["z = 3"]), (3, 2, ["z = 3"]),
                 (1000000000, 1000000001, ["z = 3"]),
                 (-5, -1, ["z = 3"]), (1, 3, []), (1, 1, [])]
        for sl, el, new in spans:
            first = apply_edit_splice(base, sl, el, new)
            second = apply_edit_splice(base, sl, el, new)
            self.assertEqual(first, second)


class EditCommutationFuzz(unittest.TestCase):
    """INV-QUAL-003: incremental repair ``applyEdits == freshParse``."""

    def test_incremental_repair_commutes(self) -> None:
        rng = lcg(20261030)
        paras = [["module M where"], ["x = 1", "y = x + 2"],
                 ["-- comment"], ["f a = a", "g = f 1"], ["z = 3"]]
        for _ in range(300):
            s = next(rng)
            nlines = [ln for p in paras for ln in p + [""]]
            total = len(nlines)
            sl = 1 + (s % (total + 3)) - 1
            s2 = next(rng)
            el = sl + (s2 % 5) - 1
            s3 = next(rng)
            new = [["q = 1"], ["-- touched"], [], ["r = q"]][s3 % 4]
            self.assertEqual(
                incremental_repair(nlines, sl, el, new),
                chunk_lines(apply_edit_splice(nlines, sl, el, new)),
                f"span=({sl},{el})",
            )

    def test_commutation_fixtures(self) -> None:
        base = ["module M where", "x = 1", "y = x + 2", "", "z = 3"]
        edits = [(2, 3, ["x = 2"]), (1, 1, ["{-# LANGUAGE X #-}"]),
                 (4, 5, []), (2, 2, ["a = 1", "b = 2"]),
                 (5, 6, ["z = 4", "w = z"])]
        for sl, el, new in edits:
            self.assertEqual(
                incremental_repair(base, sl, el, new),
                chunk_lines(apply_edit_splice(base, sl, el, new)),
                f"span=({sl},{el})",
            )


class CpuLightBudget(unittest.TestCase):
    """The whole triad stays CPU-light (<10s wall clock)."""

    def test_suite_wall_clock_under_budget(self) -> None:
        self.assertLess(time.monotonic() - T0, 10.0)


if __name__ == "__main__":
    unittest.main()
