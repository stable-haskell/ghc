#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w257 Pixel JSTG bounds raise (w257-07).

Live defect shape: 7 valid pinned-frontend Pixel tests were refused
by the retired conservative ceilings -- ``InputTooLarge`` at a
1048576 (1 MiB) byte cap and ``Uncovered "canonical container
width/token bound exceeded"`` at the 32768 width cap -- even though
the inputs are legitimate compiler output far below true DoS sizes.

Fix (``native-hs/jstg`` + ``native-hs/driver`` boundary checks only):
the three JSTG admission modules share exact finite 4x caps --
4194304 bytes (4 MiB) of source text and 131072 commas per
container, with fuel scaled 65536 -> 262144 so width still binds
before fuel on single-container extremes (see Note [Pixel JSTG
bounds] in ``BoundedInput``). ``PixelJstgValidatePerfCheck``
boundary vectors move to the new N/N+1 pairs; the boot decoder
(``BootCanonicalJson.hs``, another lane) keeps its own finite caps,
so ``BootCanonicalJsonCheck`` only records that deliberate split.
Refusal needles are byte-identical; over-cap input still refuses
fail-closed, never truncates.

* regression: the exact failing-first shapes -- a 1048577-char
  valid doc (old text N+1), a 32769-comma valid container (old
  width N+1), and a 1048577-byte file at the old 1 MiB caller cap --
  are refused by the retired bounds (encoded mirror) and admitted
  by the real rebuilt gates after the fix;
* positive (``+``): exact-N admits through the real compiled gates
  (4194304-char text, 131072-comma container at both the canonical
  gate and ``readAstDoc``, 4194304-byte ``BoundedInput`` read),
  the 18,508-wide boot peak and a 64-arm switch shape stay far
  in-cap, depth 2048 still admits, and the compiled ``consts`` probe
  pins the shared values out of the real build;
* negative (``-``): exact-N+1 refuses fail-closed with the
  historical needles (4194305-char text, 131073-comma container),
  the single documented gate/decoder edge (a 131073-entry scalar
  container the preflight admits and the decoder refuses),
  multi-giant fuel exhaustion, depth 2049, malformed docs, and
  4194305-byte ``BoundedInput`` reads all refuse deterministically.

Execution note: pure-mirror and source-pin legs always run; legs
that execute the real gates build one throwaway probe with the
system GHC (``PINNED_GHC`` or ``ghc`` on ``PATH``) into a temp dir
and skip when no GHC exists. The probe links ``base`` plus the
already-provisioned ``bytestring``/``text`` boot dependencies only.
No ``nix develop`` is spawned (ghcup GHC is used directly), so no
nested-nix evaluation can occur inside an active Nix shell.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
CANONICAL_VALIDATE = JSTG / "CanonicalValidate.hs"
BOUNDED_INPUT = JSTG / "BoundedInput.hs"
AST_HS = JSTG / "Jstg" / "Ast.hs"
PIXEL_CHECK = JSTG / "PixelJstgValidatePerfCheck.hs"
BOOT_CHECK = ROOT / "native-hs" / "driver" / "BootCanonicalJsonCheck.hs"

# Revised shared bounds (each asserted verbatim against its source).
NEW_TEXT = 4194304
NEW_WIDTH = 131072
NEW_FUEL = 262144
DEPTH = 2048
# Retired ceilings (the encoded "before" behavior only).
OLD_TEXT = 1048576
OLD_WIDTH = 32768
OLD_FUEL = 65536

WIDTH_NEEDLE = "canonical container width/token bound exceeded"
DEPTH_NEEDLE = "canonical container depth/token bound exceeded"
TEXT_NEEDLE = "canonical text length bound exceeded"
DECODER_WIDTH_NEEDLE = "AST decoder container width bound exceeded"

# Real pinned-frontend width evidence: the largest boot-archive
# module (GHC.Internal.Classes) is 18,508 wide, and the live
# CmmSwitchTest64 case carries 64 switch arms.
BOOT_PEAK_WIDTH = 18508
SWITCH_ARMS = 64


def _wide_trues(entries: int) -> str:
    return "[" + ",".join(["true"] * entries) + "]"


def _wide_zeros(entries: int) -> str:
    return "[" + ",".join(["0"] * entries) + "]"


def _preflight(text: str, width: int, fuel: int,
               textcap: int) -> tuple[str, str]:
    """Mirror ``CanonicalValidate.preflight`` with bound parameters.

    Returns ("pass"|"fail"|"uncovered", reason). Only the bound
    refusals are modeled; malformed docs classify by shape.
    """
    if len(text) > textcap:
        return ("uncovered", TEXT_NEEDLE)
    depth = 0
    remaining = fuel
    widths: list[int] = []
    instr = False
    escape = False
    for char in text:
        if instr:
            if escape:
                escape = False
            elif char == "\\":
                escape = True
            elif char == '"':
                instr = False
            continue
        if char == '"':
            instr = True
        elif char in "[{":
            if remaining <= 0 or depth >= DEPTH:
                return ("uncovered", DEPTH_NEEDLE)
            remaining -= 1
            depth += 1
            widths.append(0)
        elif char in "]}":
            if not widths:
                return ("fail", "mismatched container delimiter")
            widths.pop()
            depth -= 1
        elif char == ",":
            if not widths:
                return ("fail", "comma outside container")
            if remaining <= 0 or widths[-1] >= width:
                return ("uncovered", WIDTH_NEEDLE)
            remaining -= 1
            widths[-1] += 1
    if instr:
        return ("fail", "unterminated string")
    if widths:
        return ("fail", "unclosed container")
    return ("pass", "")


def _lex_stats(text: str) -> tuple[int, int, int]:
    """Mirror the preflight counter: (max_depth, fuel, max_commas)."""
    depth = max_depth = fuel = 0
    width_stack: list[int] = []
    max_width = 0
    instr = False
    escape = False
    for char in text:
        if instr:
            if escape:
                escape = False
            elif char == "\\":
                escape = True
            elif char == '"':
                instr = False
            continue
        if char == '"':
            instr = True
        elif char in "[{":
            depth += 1
            fuel += 1
            max_depth = max(max_depth, depth)
            width_stack.append(0)
        elif char in "]}":
            depth -= 1
            width_stack.pop()
        elif char == ",":
            fuel += 1
            width_stack[-1] += 1
            max_width = max(max_width, width_stack[-1])
    return max_depth, fuel, max_width


def _decoder_mirror(entries: int, width: int) -> str:
    """Mirror the decoder per-container entry cap."""
    return "pass" if entries <= width else "uncovered"


# Minimal canonical envelope builders (keys in code-point order, as
# the canonical gate requires). Mirrors the PixelJstgValidatePerfCheck
# validMin shape plus a spliced wide ``requires`` header.
def _global_ident(name: str) -> str:
    return ('{"entity":"binding","module":"M","name":"%s","ns":"v",'
            '"unit":"main"}' % name)


def _top_entry(name: str, body: str) -> str:
    return ('{"binder":{"exported":true,"id":%s,"reps":["lifted"]},'
            '"rhs":{"args":[],"body":%s,"ccs":"dont-care","free":[],'
            '"kind":"closure","update":"reentrant"}}'
            % (_global_ident(name), body))


def _envelope_doc(bindings: str, requires: str) -> str:
    return ('{"bindings":%s,"constructors":[],"externals":[],'
            '"format":"jstg","interface":{"hash":"%s","imports":[]},'
            '"module":{"name":"M","unit":"main"},"opt":"O1",'
            '"opt_flags":[],"producer":{"frontend":"ghc","ghc":"9.14"},'
            '"profile":{"jstg_abi":"jstg-2.2-draft",'
            '"machine_model":"jvm64","profile_id":"p",'
            '"source_profile":"s","word_bits":64},'
            '"requires":%s,"tycons":[],"version":"2.2-draft"}'
            % (bindings, "0" * 32, requires))


_LIT_NULL = '{"e":"lit","lit":{"l":"null-addr"}}'
_MIN_BINDINGS = '[{"binds":[%s],"kind":"bind","rec":false}]' % _top_entry(
    "f", _LIT_NULL)
_MIN_DOC = _envelope_doc(_MIN_BINDINGS, "[]")


PROBE_SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | Minimal verdict probe for the w257 Pixel JSTG bounds triad:
-- real-gate evidence only (canonical gate, tree decoder envelope,
-- bounded byte reader, shared constants). Test-only; not shipped.
module Main where

import BoundedInput
  ( BoundedInput (..), InputFailure (..), pixelMaxContainerWidth
  , pixelMaxJstgBytes, readBoundedInput )
import CanonicalValidate (validateCanonical)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
  ( IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr
  , stdout, utf8, withFile )
import Validate (Verdict (..))

readText :: FilePath -> IO String
readText path = withFile path ReadMode (\\handle ->
  hSetEncoding handle utf8 >> hGetContents' handle)

canonClass :: Verdict -> String
canonClass Pass = "pass"
canonClass (Fail message) = "fail:" ++ message
canonClass (Uncovered message) = "uncovered:" ++ message

astClass :: String -> String
astClass text = case parseJson text of
  Left message -> "parse-fail:" ++ message
  Right value -> case readAstDoc value of
    Left message -> "left:" ++ message
    Right _ -> "right"

boundedClass :: Either InputFailure BoundedInput -> String
boundedClass (Right got) = "right:" ++ show (byteCount got)
boundedClass (Left (InputTooLarge _ cap observed)) =
  "toobig:" ++ show observed ++ ":" ++ show cap
boundedClass (Left (InvalidCap cap)) = "badcap:" ++ show cap
boundedClass (Left _) = "other"

reportGate :: FilePath -> IO ()
reportGate path = do
  text <- readText path
  putStrLn (path ++ "|canon=" ++ canonClass (validateCanonical text))

reportAst :: FilePath -> IO ()
reportAst path = do
  text <- readText path
  putStrLn (path ++ "|ast=" ++ astClass text)

reportBounded :: Integer -> FilePath -> IO ()
reportBounded cap path = do
  result <- readBoundedInput cap path
  putStrLn ("bounded=" ++ boundedClass result ++ "|cap=" ++ show cap)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    "consts" : _ -> putStrLn
      ("bytes=" ++ show pixelMaxJstgBytes
        ++ " width=" ++ show pixelMaxContainerWidth)
    "gate" : files -> mapM_ reportGate files
    "ast" : files -> mapM_ reportAst files
    ["bounded", capText, path] -> reportBounded (read capText) path
    _ -> do
      hPutStrLn stderr
        "usage: probe consts | gate FILE... | ast FILE... | bounded CAP FILE"
      exitFailure
"""


def ghc_binary() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def build_probe(ghc: str, target: Path, outdir: Path,
                bindir: Path) -> Path:
    env = dict(os.environ)
    binary = bindir / target.stem
    cmd = [ghc, "--make", "-Wall", "-Werror", "-Wcompat",
           "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
           "-Widentities", "-Wredundant-constraints",
           "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "text",
           "-inative-hs/jstg",
           str(target), "-outputdir", str(outdir), "-o", str(binary)]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=280,
                          cwd=str(ROOT), env=env)
    assert proc.returncode == 0, (
        "%s fails the lane gate:\\n%s" % (target.name, proc.stderr[-3000:]))
    return binary


PROBE: Path | None = None
GATE: dict[str, str] = {}
AST: dict[str, str] = {}
BOUNDED: dict[str, str] = {}
CONSTS = ""


def setUpModule() -> None:
    """Build the probe once and capture every real-gate verdict."""
    global PROBE, GATE, AST, BOUNDED, CONSTS
    ghc = ghc_binary()
    if ghc is None:
        return
    tmp = tempfile.mkdtemp(prefix="pixel-w257-bounds-")
    tmp_path = Path(tmp)
    outdir = tmp_path / "obj"
    bindir = tmp_path / "bin"
    docs = tmp_path / "docs"
    outdir.mkdir()
    bindir.mkdir()
    docs.mkdir()
    cases = {
        # Retired text ceiling N+1: refused before, admitted now.
        "text-old-Nplus1": '"' + "a" * (OLD_TEXT - 1) + '"',
        # New text ceiling exact N (pass) and N+1 (refuse).
        "text-new-N": '"' + "a" * (NEW_TEXT - 2) + '"',
        "text-new-Nplus1": '"' + "a" * (NEW_TEXT - 1) + '"',
        # Retired width N+1 (32769 commas): refused before, admittable
        # container now (entries stay far below the new decoder cap).
        "wide-old-Nplus1": _envelope_doc(_MIN_BINDINGS,
                                         _wide_zeros(OLD_WIDTH + 2)),
        # New width exact N entries at gate and decoder (envelope doc;
        # 131071 commas ride with the 131072 entries).
        "wide-new-N": _envelope_doc(_MIN_BINDINGS,
                                    _wide_trues(NEW_WIDTH)),
        # New width N+1 commas (131073 commas over 131074 entries):
        # gate refuses.
        "wide-new-Nplus1": _envelope_doc(_MIN_BINDINGS,
                                         _wide_trues(NEW_WIDTH + 2)),
        # Documented gate/decoder edge: preflight admits (exactly
        # NEW_WIDTH commas) while the decoder refuses the NEW_WIDTH+1
        # entries fail-closed.
        "decoder-edge": _envelope_doc(_MIN_BINDINGS,
                                      _wide_zeros(NEW_WIDTH + 1)),
        # Real-corpus shapes: boot peak width, switch arms, minimum.
        "wide-boot-peak": _envelope_doc(_MIN_BINDINGS,
                                        _wide_trues(BOOT_PEAK_WIDTH)),
        "switch-64": '{"alts":[%s],"e":"case"}' % ",".join(
            ["0"] * SWITCH_ARMS),
        "doc-min": _MIN_DOC,
        # Depth is unchanged: 2048 admits, 2049 refuses.
        "depth-2048": "[" * DEPTH + "]" * DEPTH,
        "depth-2049": "[" * (DEPTH + 1) + "]" * (DEPTH + 1),
        # Malformed docs still Fail (never Uncovered, never Pass).
        "malformed-truncated": _MIN_DOC[:120],
        "malformed-trailing-space": _MIN_DOC + " ",
        # Two max-width siblings plus a trailing empty array exhaust
        # the 262144 fuel budget: fail-closed, never admitted.
        "fuel-multi-giant": ("[" + _wide_zeros(NEW_WIDTH - 1) + ","
                             + _wide_zeros(NEW_WIDTH - 1) + ",[]]"),
        # A 12.4 MB GHC.Internal.Classes-scale doc trips text first.
        "text-huge-module": '"' + "a" * (12 * 1024 * 1024) + '"',
    }
    paths = []
    for name, text in cases.items():
        path = docs / (name + ".json")
        path.write_text(text, encoding="utf-8")
        paths.append(str(path))
    binary = build_probe(ghc, _write_probe(tmp_path), outdir, bindir)
    PROBE = binary
    proc = subprocess.run([str(binary), "consts"], capture_output=True,
                          text=True, timeout=60, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-2000:]
    CONSTS = proc.stdout.strip()
    proc = subprocess.run([str(binary), "gate"] + paths,
                          capture_output=True, text=True, timeout=280,
                          cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-2000:]
    for line in proc.stdout.splitlines():
        head, _, verdict = line.partition("|canon=")
        GATE[Path(head).stem] = verdict
    proc = subprocess.run([str(binary), "ast"] + paths,
                          capture_output=True, text=True, timeout=280,
                          cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-2000:]
    for line in proc.stdout.splitlines():
        head, _, verdict = line.partition("|ast=")
        AST[Path(head).stem] = verdict
    blob = tmp_path / "blobs"
    blob.mkdir()
    files = {
        "empty": b"",
        "tiny": b'{"a":0}',
        "old-Nplus1": b"0" * (OLD_TEXT + 1),
        "new-N": b"a" * NEW_TEXT,
        "new-Nplus1": b"a" * (NEW_TEXT + 1),
    }
    for name, content in files.items():
        (blob / name).write_bytes(content)
    for name, cap in (("empty", 0), ("tiny", 0),
                      ("old-Nplus1", OLD_TEXT), ("old-Nplus1", NEW_TEXT),
                      ("new-N", NEW_TEXT), ("new-Nplus1", NEW_TEXT)):
        path = str(blob / name)
        proc = subprocess.run([str(binary), "bounded", str(cap), path],
                              capture_output=True, text=True, timeout=60,
                              cwd=str(ROOT))
        assert proc.returncode == 0, proc.stderr[-2000:]
        BOUNDED["%s@%d" % (name, cap)] = proc.stdout.strip()


def _write_probe(tmp_path: Path) -> Path:
    probe = tmp_path / "W257BoundsProbe.hs"
    probe.write_text(PROBE_SOURCE, encoding="utf-8")
    return probe


def tearDownModule() -> None:
    import shutil as _shutil
    global PROBE
    if PROBE is not None:
        _shutil.rmtree(PROBE.parent.parent, ignore_errors=True)
        PROBE = None


def require_probe(test: unittest.TestCase) -> None:
    if PROBE is None:
        test.skipTest("no GHC available (PINNED_GHC/ghc)")


class W257Regression(unittest.TestCase):
    """Regression: the exact failing-first shapes now pass."""

    def test_old_text_ceiling_refused_before(self) -> None:
        """A 1048577-char valid doc exceeds the retired 1 MiB cap."""
        doc = '"' + "a" * (OLD_TEXT - 1) + '"'
        self.assertEqual(len(doc), OLD_TEXT + 1)
        self.assertEqual(_preflight(doc, OLD_WIDTH, OLD_FUEL, OLD_TEXT),
                         ("uncovered", TEXT_NEEDLE))

    def test_old_width_ceiling_refused_before(self) -> None:
        """32769 commas exceed the retired 32768 width cap."""
        doc = _wide_zeros(OLD_WIDTH + 2)
        _, _, commas = _lex_stats(doc)
        self.assertEqual(commas, OLD_WIDTH + 1)
        self.assertEqual(_preflight(doc, OLD_WIDTH, OLD_FUEL, OLD_TEXT),
                         ("uncovered", WIDTH_NEEDLE))
        self.assertEqual(_decoder_mirror(OLD_WIDTH + 2, OLD_WIDTH),
                         "uncovered")

    def test_retired_shapes_admitted_after_fix(self) -> None:
        """The real rebuilt gates admit both retired-ceiling shapes."""
        require_probe(self)
        self.assertEqual(GATE["text-old-Nplus1"], "pass")
        self.assertEqual(GATE["wide-old-Nplus1"], "pass")
        self.assertEqual(AST["wide-old-Nplus1"], "right")
        # The old 1 MiB caller cap still refuses the 1048577-byte file
        # (Byte-exact InputTooLarge), while the shared 4 MiB cap admits
        # the identical bytes.
        self.assertTrue(
            BOUNDED["old-Nplus1@%d" % OLD_TEXT].startswith("bounded=toobig:"),
            BOUNDED["old-Nplus1@%d" % OLD_TEXT])
        self.assertEqual(BOUNDED["old-Nplus1@%d" % NEW_TEXT],
                         "bounded=right:%d|cap=%d" % (OLD_TEXT + 1, NEW_TEXT))

    def test_source_pins_new_shared_constants(self) -> None:
        """All three modules carry the exact shared finite caps."""
        canon = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("length (take %d source) > %d"
                      % (NEW_TEXT + 1, NEW_TEXT), canon)
        self.assertIn("scan %d" % NEW_FUEL, canon)
        self.assertIn("count >= %d" % NEW_WIDTH, canon)
        self.assertNotIn("take %d" % (OLD_TEXT + 1), canon)
        self.assertNotIn("count >= %d" % OLD_WIDTH + " ", canon)
        bounded = BOUNDED_INPUT.read_text(encoding="utf-8")
        self.assertIn("pixelMaxJstgBytes :: Integer", bounded)
        self.assertIn("pixelMaxJstgBytes = %d" % NEW_TEXT, bounded)
        self.assertIn("pixelMaxContainerWidth :: Int", bounded)
        self.assertIn("pixelMaxContainerWidth = %d" % NEW_WIDTH, bounded)
        ast = AST_HS.read_text(encoding="utf-8")
        self.assertEqual(ast.count("envMaxWidth = %d" % NEW_WIDTH), 2)
        self.assertIn("envMaxChars = %d" % NEW_TEXT, ast)
        self.assertIn("envMaxNodes = %d" % (NEW_FUEL + 1), ast)
        self.assertIn("envMaxDepth = %d" % DEPTH, ast)
        self.assertNotIn("envMaxWidth = %d" % OLD_WIDTH, ast)

    def test_refusal_needles_byte_stable(self) -> None:
        """Over-cap inputs report the exact historical diagnostics."""
        canon = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn('Uncovered "%s"' % WIDTH_NEEDLE, canon)
        self.assertIn('Uncovered "%s"' % DEPTH_NEEDLE, canon)
        self.assertIn('Uncovered "%s"' % TEXT_NEEDLE, canon)
        ast = AST_HS.read_text(encoding="utf-8")
        self.assertIn('"%s"' % DECODER_WIDTH_NEEDLE, ast)

    def test_notes_record_shared_raise(self) -> None:
        """The raise is justified in the named Notes, not silent."""
        self.assertIn("Note [Pixel JSTG bounds]",
                      BOUNDED_INPUT.read_text(encoding="utf-8"))
        canon = CANONICAL_VALIDATE.read_text(encoding="utf-8")
        self.assertIn("Note [Pixel JSTG bounds]", canon)
        self.assertIn("Note [Canonical validation bounds]", canon)
        self.assertIn("Note [Pixel JSTG bounds] in", canon)
        ast = AST_HS.read_text(encoding="utf-8")
        self.assertIn("Note [Pixel JSTG bounds]", ast)
        self.assertIn("single documented edge", ast)


class W257Positive(unittest.TestCase):
    """Positive (+): exact-N and real-corpus inputs admit."""

    def test_consts_probe_pins_shared_values(self) -> None:
        """The real build exports bytes=4194304 width=131072."""
        require_probe(self)
        self.assertEqual(CONSTS, "bytes=%d width=%d" % (NEW_TEXT, NEW_WIDTH))

    def test_exact_N_text_admits(self) -> None:
        """A 4194304-char doc passes the real canonical gate."""
        require_probe(self)
        doc_len = len('"' + "a" * (NEW_TEXT - 2) + '"')
        self.assertEqual(doc_len, NEW_TEXT)
        self.assertEqual(GATE["text-new-N"], "pass")

    def test_exact_N_width_admits_gate_and_decoder(self) -> None:
        """131072 entries pass the gate and decode (131071 commas)."""
        require_probe(self)
        self.assertEqual(GATE["wide-new-N"], "pass")
        self.assertEqual(AST["wide-new-N"], "right")
        doc = _wide_trues(NEW_WIDTH)
        _, fuel, commas = _lex_stats(doc)
        self.assertEqual(commas, NEW_WIDTH - 1)
        self.assertEqual(_preflight(doc, NEW_WIDTH, NEW_FUEL, NEW_TEXT),
                         ("pass", ""))
        self.assertEqual(_decoder_mirror(NEW_WIDTH, NEW_WIDTH), "pass")

    def test_real_corpus_shapes_stay_in_cap(self) -> None:
        """Boot peak, switch arms, minimum and depth-2048 admit."""
        require_probe(self)
        for name in ("wide-boot-peak", "switch-64", "doc-min",
                     "depth-2048"):
            with self.subTest(name=name):
                self.assertEqual(GATE[name], "pass", name)
        self.assertEqual(AST["wide-boot-peak"], "right")
        self.assertEqual(AST["doc-min"], "right")

    def test_fuel_still_binds_after_width(self) -> None:
        """A max-width container costs 131072 fuel < 262144."""
        doc = _wide_zeros(NEW_WIDTH)
        _, fuel, commas = _lex_stats(doc)
        self.assertEqual(commas, NEW_WIDTH - 1)
        self.assertEqual(fuel, NEW_WIDTH)
        self.assertLess(fuel, NEW_FUEL)
        self.assertLess(len(doc), NEW_TEXT)
        self.assertEqual(_preflight(doc, NEW_WIDTH, NEW_FUEL, NEW_TEXT),
                         ("pass", ""))

    def test_bounded_input_exact_cap_bytes(self) -> None:
        """4194304 bytes read cleanly at the shared cap."""
        require_probe(self)
        self.assertEqual(BOUNDED["new-N@%d" % NEW_TEXT],
                         "bounded=right:%d|cap=%d" % (NEW_TEXT, NEW_TEXT))
        self.assertEqual(BOUNDED["empty@0"], "bounded=right:0|cap=0")

    def test_check_vectors_track_new_bound(self) -> None:
        """PixelJstgValidatePerfCheck pins N/N+1 at the new caps."""
        text = PIXEL_CHECK.read_text(encoding="utf-8")
        self.assertIn("canon-width-131072", text)
        self.assertIn("canon-width-131073", text)
        self.assertIn("canon-text-4194304", text)
        self.assertIn("canon-text-4194305", text)
        self.assertNotIn("canon-width-32768", text)
        self.assertNotIn("canon-width-32769", text)
        self.assertIn("131072", text)
        boot = BOOT_CHECK.read_text(encoding="utf-8")
        self.assertIn("w257", boot)


class W257Negative(unittest.TestCase):
    """Negative (-): N+1 and malformed inputs refuse fail-closed."""

    def test_Nplus1_text_refuses_with_needle(self) -> None:
        """A 4194305-char doc is Uncovered with the text needle."""
        require_probe(self)
        self.assertEqual(len('"' + "a" * (NEW_TEXT - 1) + '"'), NEW_TEXT + 1)
        verdict = GATE["text-new-Nplus1"]
        self.assertTrue(verdict.startswith("uncovered:"), verdict)
        self.assertIn(TEXT_NEEDLE, verdict)

    def test_Nplus1_width_refuses_with_needle(self) -> None:
        """131073 commas are Uncovered with the width needle."""
        require_probe(self)
        verdict = GATE["wide-new-Nplus1"]
        self.assertTrue(verdict.startswith("uncovered:"), verdict)
        self.assertIn(WIDTH_NEEDLE, verdict)

    def test_documented_gate_decoder_edge(self) -> None:
        """131073 entries: gate admits, decoder refuses fail-closed."""
        require_probe(self)
        self.assertEqual(GATE["decoder-edge"], "pass")
        verdict = AST["decoder-edge"]
        self.assertTrue(verdict.startswith("left:"), verdict)
        self.assertIn(DECODER_WIDTH_NEEDLE, verdict)

    def test_multi_giant_exhausts_fuel_fail_closed(self) -> None:
        """Past-budget docs refuse; never admitted, never truncated."""
        require_probe(self)
        verdict = GATE["fuel-multi-giant"]
        self.assertTrue(verdict.startswith("uncovered:"), verdict)
        self.assertTrue(WIDTH_NEEDLE in verdict
                        or DEPTH_NEEDLE in verdict, verdict)
        doc = ("[" + _wide_zeros(NEW_WIDTH - 1) + ","
               + _wide_zeros(NEW_WIDTH - 1) + ",[]]")
        _, fuel, _ = _lex_stats(doc)
        self.assertGreater(fuel, NEW_FUEL)

    def test_huge_module_trips_text_not_fuel(self) -> None:
        """A 12.4 MB-scale doc trips the text cap first."""
        self.assertGreater(12 * 1024 * 1024, NEW_TEXT)
        doc = '"' + "a" * (12 * 1024 * 1024) + '"'
        self.assertEqual(_preflight(doc, NEW_WIDTH, NEW_FUEL, NEW_TEXT),
                         ("uncovered", TEXT_NEEDLE))
        if PROBE is not None:
            self.assertIn(TEXT_NEEDLE, GATE["text-huge-module"])

    def test_depth_2049_still_refuses(self) -> None:
        """Depth is unchanged: 2049 nests refuse with the needle."""
        require_probe(self)
        verdict = GATE["depth-2049"]
        self.assertTrue(verdict.startswith("uncovered:"), verdict)
        self.assertIn(DEPTH_NEEDLE, verdict)

    def test_malformed_still_fail(self) -> None:
        """Truncated and padded docs Fail, never Pass/Uncovered."""
        require_probe(self)
        for name in ("malformed-truncated", "malformed-trailing-space"):
            with self.subTest(name=name):
                self.assertTrue(GATE[name].startswith("fail:"), GATE[name])

    def test_bounded_Nplus1_and_zero_cap_refuse(self) -> None:
        """4194305 bytes at the cap refuse; cap 0 admits empty only."""
        require_probe(self)
        verdict = BOUNDED["new-Nplus1@%d" % NEW_TEXT]
        self.assertTrue(verdict.startswith("bounded=toobig:"), verdict)
        self.assertTrue(BOUNDED["tiny@0"].startswith("bounded=toobig:"),
                        BOUNDED["tiny@0"])

    def test_no_benchmark_special_casing(self) -> None:
        """The raised bounds are general: no benchmark vocabulary."""
        for path in (CANONICAL_VALIDATE, BOUNDED_INPUT, AST_HS):
            text = path.read_text(encoding="utf-8").lower()
            self.assertNotIn("nofib", text, path.name)
            self.assertNotIn("stackage", text, path.name)


if __name__ == "__main__":
    unittest.main()
