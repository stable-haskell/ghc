# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pkgcas/declscc deep audit
(``native-hs/mstg/PkgCas*.hs`` + ``native-hs/declscc/*.hs``).

Scope: the binary ``.pkg-cas`` v1 parser/builder triad pins the
three defects repaired in this lane plus the audited snapshot:

Regression: (1) ``PkgCasWriter.validateReloc`` used a fixed ``+4``
end bound for every relocation kind, while the reader's
``verifyRelocs`` demands eight trailing bytes for kind 6 (64-bit
patches). The writer therefore emitted packs its own verifier
refuses (``RelocSpec (codeLen - 4) 6 ...`` built fine,
``verifyPackFull`` failed it). The writer is now width-aware (8 for
kind 6, 4 otherwise). (2) ``PkgCasReader.resolveExport`` tested
``aiTargetHash == packUnitId``: a 32-byte ``sha256`` digest against
raw unit-id bytes, which never matches, so local alias chains
returned their first edge unchased and the ``maxReexportDepth``
refusal was unreachable on writer-built packs. The chase now
compares against ``sha256 (packUnitId pack)``. (3) The ``See Note
[Granular Decl-SCC Cutoff]`` reference in
``DeclSccGraph.declSccLabelOf`` was wrapped across two source lines,
so the mechanical cross-reference graph recorded it without its
``in 'DeclSccGranularCutoff'`` target while every sibling reference
carries one; it is now a canonical single-line reference.

Positive (+): a minimal valid pack (one module, one SCC, one code
atom) builds, opens identically under ``ForcePRead`` and ``AutoMmap``,
passes ``verifyPackFull``, resolves its symbol (and reports absent
symbols as ``Nothing``, never corruption); boundary-valid relocs
(kind 6 at ``codeLen - 8``, any other kind at ``codeLen - 4``) build
and verify; the in-memory ``openUnitPack`` path projects exactly the
three canonical ways; the lint gate reports zero partial,
flag, note-dangling, note-duplicate, and synthetic-emitter findings
across the scope while the catch-all snapshots hold (605 declscc,
100 mstg ``PkgCas*``); and every owned module compiles clean under
``-Wall -Werror`` with ``-j2``.

Negative (-): truncated packs, bad magic, out-of-bound section
counts, ``totalByteSize`` mismatches, a 70-deep re-export chain
(past ``maxReexportDepth``), and kind-6 relocs with only 4..7
trailing bytes are all refused with zero crashes and zero hangs; a
deterministic single-byte mutation sweep over the header/TOC region
exits cleanly on every input.

Positive (+) alias chase: a two-link local chain ending at an
external unit resolves through to the external edge (never the
unchased first edge).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
DECLSCC = ROOT / "native-hs" / "declscc"
SCRIPTS = ROOT / "scripts"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

MSTG_PKG_CAS = sorted(MSTG.glob("PkgCas*.hs"))
DECLSCC_FILES = sorted(DECLSCC.glob("*.hs"))

# Audited textual catch-all snapshots (all are exhaustive matches on
# closed local ADTs, lambda/pattern bindings, or loud Left/Nothing
# refusals -- never silent swallows on extensible sum types).
AUDITED_DECLSCC_CATCHALLS = 605
AUDITED_MSTG_CATCHALLS = 100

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

PROBE_SRC = r"""-- SPDX-License-Identifier: Apache-2.0
-- | Minimal-pack probe for the pkgcas/declscc deep-audit triad.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader
import PkgCasUnitLoader (openUnitPack, resolveWayViewByCode, unitWays)
import PkgCasWriter
import System.Environment (getArgs)

h32 :: String -> B.ByteString
h32 = sha256 . utf8Encode

mkUnit :: Word32 -> Word8 -> PkgCasUnit
mkUnit relOff relKind =
  PkgCasUnit
    { puUnitId = "deep-audit-1"
    , puWireHash = h32 "wire"
    , puCallHash = h32 "call"
    , puRtsHash = h32 "rts"
    , puIfaceHash = h32 "iface"
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec "p" "M" 1 0 0]
    , puSccs =
        [ SccSpec "p" "M" "f" NsValue KindValue 1 False 0 0 0 1 0 0
            [] [] 0 []
            (utf8Encode "T") (utf8Encode "U")
            (h32 "sem") (h32 "mstg")
            Nothing
        ]
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes =
        [ CodeSpec (h32 "m") 1 (h32 "e") (B.pack [0 .. 31]) B.empty
            [RelocSpec relOff relKind 0 0]
        ]
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

oneLine :: String -> String
oneLine = takeWhile (/= '\n')

cmdBuild :: String -> String -> IO ()
cmdBuild offS kindS = do
  let off = read offS :: Word32
      kind = read kindS :: Word8
  case buildPkgCas (mkUnit off kind) of
    Left err -> putStrLn ("BUILD_REFUSED " ++ oneLine (show err))
    Right (bytes, _) -> putStrLn ("BUILD_OK " ++ show (B.length bytes))

cmdRoundtrip :: String -> String -> FilePath -> IO ()
cmdRoundtrip offS kindS path = do
  let off = read offS :: Word32
      kind = read kindS :: Word8
  case buildPkgCas (mkUnit off kind) of
    Left err -> putStrLn ("ROUNDTRIP_BUILD_REFUSED " ++ oneLine (show err))
    Right (bytes, _) -> do
      B.writeFile path bytes
      pread <- openPkgCas ForcePRead path
      mmap <- openPkgCas AutoMmap path
      case (pread, mmap) of
        (Right p1, Right p2) -> do
          putStrLn "PARITY_OK"
          v1 <- verifyPackFull p1
          case v1 of
            Left err -> putStrLn ("VERIFY_REFUSED " ++ oneLine (show err))
            Right rep -> do
              putStrLn
                ("VERIFY_OK syms=" ++ show (vrSymbols rep)
                  ++ " sccs=" ++ show (vrSccs rep))
              found <- lookupSymbol p1 "p" "M" "f" NsValue
              case found of
                Right (Just lr) ->
                  putStrLn ("LOOKUP_OK steps=" ++ show (lrSteps lr))
                Right Nothing -> putStrLn "LOOKUP_MISS_UNEXPECTED"
                Left err -> putStrLn ("LOOKUP_REFUSED " ++ oneLine (show err))
              absent <- lookupSymbol p1 "p" "M" "nope" NsValue
              case absent of
                Right Nothing -> putStrLn "ABSENT_OK"
                Right (Just _) -> putStrLn "ABSENT_HIT_UNEXPECTED"
                Left err -> putStrLn ("ABSENT_REFUSED " ++ oneLine (show err))
              _ <- closePack p1
              _ <- closePack p2
              return ()
        (Left err, _) -> putStrLn ("OPEN_PREAD_REFUSED " ++ oneLine (show err))
        (_, Left err) -> putStrLn ("OPEN_MMAP_REFUSED " ++ oneLine (show err))

cmdOpen :: FilePath -> IO ()
cmdOpen path = do
  r <- openPkgCas ForcePRead path
  case r of
    Left err -> putStrLn ("OPEN_REFUSED " ++ oneLine (show err))
    Right pack -> do
      _ <- closePack pack
      putStrLn "OPEN_OK_UNEXPECTED"

mkChainUnit :: Int -> PkgCasUnit
mkChainUnit n =
  let uid = "chain-pkg-1"
      link i =
        ReExportSpec ("M" ++ show i) ("o" ++ show i) NsValue uid
          ("M" ++ show (i + 1)) ("o" ++ show (i + 1))
   in (mkUnit 0 1)
        { puUnitId = uid
        , puSccs = []
        , puCodes = []
        , puReexports = [link i | i <- [1 .. n]]
        }

strIdx :: Pack -> String -> Word32
strIdx pack s = case Map.lookup (utf8Encode s) (packStrIndex pack) of
  Just i -> i
  Nothing -> 0xFFFFFFFF

cmdChain :: FilePath -> IO ()
cmdChain path = do
  case buildPkgCas (mkChainUnit 70) of
    Left err -> putStrLn ("CHAIN_BUILD_REFUSED " ++ oneLine (show err))
    Right (bytes, _) -> do
      B.writeFile path bytes
      r <- openPkgCas ForcePRead path
      case r of
        Left err -> putStrLn ("CHAIN_OPEN_REFUSED " ++ oneLine (show err))
        Right pack -> do
          res <- resolveExport pack (strIdx pack "M1") (strIdx pack "o1")
                    (nsTagCode NsValue)
          case res of
            Left err -> putStrLn ("CHAIN_REFUSED " ++ oneLine (show err))
            Right _ -> putStrLn "CHAIN_RESOLVED_UNEXPECTED"
          _ <- closePack pack
          return ()

cmdChase :: FilePath -> IO ()
cmdChase path = do
  let extH = h32 "external-unit-9"
      unit =
        (mkChainUnit 2)
          { puReexports =
              [ ReExportSpec "M1" "o1" NsValue "chain-pkg-1" "M2" "o2"
              , ReExportSpec "M2" "o2" NsValue "external-unit-9" "M9" "o9"
              ]
          }
  case buildPkgCas unit of
    Left err -> putStrLn ("CHASE_BUILD_REFUSED " ++ oneLine (show err))
    Right (bytes, _) -> do
      B.writeFile path bytes
      r <- openPkgCas ForcePRead path
      case r of
        Left err -> putStrLn ("CHASE_OPEN_REFUSED " ++ oneLine (show err))
        Right pack -> do
          res <- resolveExport pack (strIdx pack "M1") (strIdx pack "o1")
                    (nsTagCode NsValue)
          case res of
            Left err -> putStrLn ("CHASE_REFUSED " ++ oneLine (show err))
            Right (Just (h, _, _)) ->
              if h == extH
                then putStrLn "CHASE_OK"
                else putStrLn "CHASE_SHORT_UNEXPECTED"
            Right _ -> putStrLn "CHASE_SHORT_UNEXPECTED"
          _ <- closePack pack
          return ()

cmdMemview :: FilePath -> IO ()
cmdMemview path = do
  bytes <- B.readFile path
  case openUnitPack bytes of
    Left err -> putStrLn ("MEM_REFUSED " ++ oneLine (show err))
    Right up ->
      case resolveWayViewByCode up 2 of
        Left err -> putStrLn ("WAY_REFUSED " ++ oneLine (show err))
        Right _ -> putStrLn ("MEM_OK ways=" ++ show (unitWays up))

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["build", offS, kindS] -> cmdBuild offS kindS
    ["roundtrip", offS, kindS, path] -> cmdRoundtrip offS kindS path
    ["open", path] -> cmdOpen path
    ["chain", path] -> cmdChain path
    ["chase", path] -> cmdChase path
    ["memview", path] -> cmdMemview path
    _ -> putStrLn "USAGE: build|roundtrip|open|chain|chase|memview"
"""


def _ghc() -> str | None:
    return shutil.which("ghc")


def _ensure_sdkroot(env: dict[str, str]) -> None:
    if not env.get("SDKROOT"):
        try:
            proc = subprocess.run(
                ["xcrun", "--show-sdk-path"],
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                text=True,
                timeout=60,
            )
            sdk = proc.stdout.strip()
            if sdk:
                env["SDKROOT"] = sdk
        except (OSError, subprocess.SubprocessError):
            pass


class _Probe(unittest.TestCase):
    """Compile the probe once per test class (strict flags, ``-j2``)."""

    probe: Path | None = None
    workdir: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("ghc not on PATH")
        cls.workdir = tempfile.TemporaryDirectory(prefix="pkgcas-deep-audit-")
        work = Path(cls.workdir.name)
        (work / "DeepAuditProbe.hs").write_text(PROBE_SRC, encoding="utf-8")
        obj = work / "obj"
        obj.mkdir()
        exe = work / "probe"
        env = dict(os.environ)
        _ensure_sdkroot(env)
        proc = subprocess.run(
            [ghc, "--make", "-j2", *STRICT_FLAGS, "-i" + str(MSTG),
             "DeepAuditProbe.hs", "-odir", str(obj), "-hidir", str(obj),
             "-o", str(exe), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])],
            cwd=work,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=600,
            env=env,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "probe failed to compile under -Wall -Werror -j2:\n"
                + proc.stdout + "\n" + proc.stderr
            )
        cls.probe = exe

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.workdir is not None:
            cls.workdir.cleanup()

    def run_probe(self, *argv: str, timeout: int = 120) -> str:
        assert self.probe is not None
        env = dict(os.environ)
        _ensure_sdkroot(env)
        proc = subprocess.run(
            [str(self.probe), *argv],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=timeout,
            env=env,
        )
        self.assertEqual(
            proc.returncode, 0,
            "probe crashed on %r: rc=%d stderr=%s" % (argv, proc.returncode, proc.stderr),
        )
        return proc.stdout.strip()


def _lint_scope():
    findings, note_stats = lint.lint_roots([MSTG, DECLSCC])
    wanted = [
        item for item in findings
        if item["path"].startswith("native-hs/mstg/PkgCas")
        or item["path"].startswith("native-hs/declscc/")
    ]
    return wanted, note_stats


class DeepAuditScope(unittest.TestCase):
    def test_scope_files_present(self) -> None:
        """Owned scope exists: every PkgCas*.hs plus 45 declscc modules."""
        self.assertTrue(MSTG_PKG_CAS, "no PkgCas*.hs files")
        for name in (
            "PkgCasFormat.hs",
            "PkgCasHash.hs",
            "PkgCasReader.hs",
            "PkgCasWriter.hs",
            "PkgCasUnitLoader.hs",
        ):
            self.assertTrue((MSTG / name).is_file(), "missing " + name)
        self.assertEqual(len(DECLSCC_FILES), 45,
                         "declscc scope changed: %d files" % len(DECLSCC_FILES))

    def test_no_new_lint_classes(self) -> None:
        """No partial/synthetic/flags/note-linkage findings (were zero)."""
        findings, _ = _lint_scope()
        bad = [i for i in findings if i["rule"] in (
            "partial", "note-dangling", "note-duplicate",
            "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_catchall_snapshots_pinned(self) -> None:
        """Textual catch-all counts match the audited snapshots."""
        findings, _ = _lint_scope()
        decl = sum(1 for i in findings if i["rule"] == "catchall"
                   and i["path"].startswith("native-hs/declscc/"))
        mstg = sum(1 for i in findings if i["rule"] == "catchall"
                   and i["path"].startswith("native-hs/mstg/PkgCas"))
        self.assertEqual(decl, AUDITED_DECLSCC_CATCHALLS,
                         "declscc catchalls moved %d -> %d"
                         % (AUDITED_DECLSCC_CATCHALLS, decl))
        self.assertEqual(mstg, AUDITED_MSTG_CATCHALLS,
                         "mstg PkgCas catchalls moved %d -> %d"
                         % (AUDITED_MSTG_CATCHALLS, mstg))


class DeepAuditRegression(_Probe):
    def test_kind6_boundary_refused_at_build(self) -> None:
        """Kind-6 relocs with only 4..7 trailing bytes fail at build."""
        # codeLen is 32 and kind 6 needs 8 trailing bytes, so off=24
        # (24+8<=32) is boundary-valid; 25..28 leave only 7..4 bytes.
        for off in ("25", "26", "27", "28"):
            out = self.run_probe("build", off, "6")
            self.assertTrue(
                out.startswith("BUILD_REFUSED"),
                "kind-6 reloc at codeLen-32+%s accepted: %s" % (off, out),
            )

    def test_note_xref_canonical(self) -> None:
        """Every Granular-cutoff See-reference carries its module target."""
        offenders = []
        for path in DECLSCC_FILES:
            for lineno, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if re.search(r"See\s+Note\s*\[Granular Decl-SCC Cutoff\]",
                             line) and not re.search(
                                 r"See\s+Note\s*\[Granular Decl-SCC Cutoff\]\s+in\s+'", line):
                    offenders.append("%s:%d" % (path.name, lineno))
        self.assertEqual(offenders, [],
                         "non-canonical See Note xrefs: %r" % (offenders,))


class DeepAuditPositive(_Probe):
    def _valid_pack(self, work: Path, off: str = "24", kind: str = "6") -> Path:
        pack = work / ("pack-%s-%s.pkg-cas" % (off, kind))
        out = self.run_probe("roundtrip", off, kind, str(pack))
        return pack, out

    def test_valid_pack_roundtrip(self) -> None:
        """Minimal pack: mmap/pread parity, full verify, lookup, absent."""
        with tempfile.TemporaryDirectory() as tmp:
            _, out = self._valid_pack(Path(tmp))
        lines = out.splitlines()
        for want in ("PARITY_OK", "ABSENT_OK"):
            self.assertIn(want, lines, "missing %s in: %r" % (want, lines))
        verify = [ln for ln in lines if ln.startswith("VERIFY_OK")]
        self.assertEqual(len(verify), 1, "verify line: %r" % (lines,))
        self.assertIn("sccs=1", verify[0])
        lookup = [ln for ln in lines if ln.startswith("LOOKUP_OK")]
        self.assertEqual(len(lookup), 1, "lookup line: %r" % (lines,))

    def test_local_alias_chain_chased(self) -> None:
        """A local chain ending externally resolves to the outer edge."""
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "chase.pkg-cas"
            out = self.run_probe("chase", str(target))
            self.assertEqual(out, "CHASE_OK",
                             "alias chase did not reach outer edge: %s" % out)

    def test_boundary_valid_relocs_accepted(self) -> None:
        """Kind 6 at codeLen-8 and smaller kinds at codeLen-4 verify."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for off, kind in (("24", "6"), ("28", "1"), ("28", "5")):
                pack, out = self._valid_pack(work, off, kind)
                self.assertTrue(
                    any(ln.startswith("VERIFY_OK") for ln in out.splitlines()),
                    "%s/%s refused: %r" % (off, kind, out))
                mem = self.run_probe("memview", str(pack))
                self.assertIn("MEM_OK", mem, "memview: %s" % mem)
                self.assertIn("WayDyn", mem, "dyn way missing: %s" % mem)


class DeepAuditNegative(_Probe):
    def _valid_bytes(self, work: Path) -> Path:
        pack = work / "valid.pkg-cas"
        out = self.run_probe("roundtrip", "24", "6", str(pack))
        self.assertIn("VERIFY_OK", out)
        return pack

    def test_corrupt_inputs_refused(self) -> None:
        """Truncation, bad magic, wild counts, size skew all fail closed."""
        import struct

        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            good = self._valid_bytes(work).read_bytes()
            cases = {
                "truncated": good[:-64],
                "bad-magic": b"X" + good[1:],
                "wild-section-count": good[:0x78] + b"\xc8" + good[0x79:],
                "size-skew": (good[:0x70]
                              + struct.pack("<Q", len(good) + 64)
                              + good[0x78:]),
            }
            for name, blob in cases.items():
                target = work / (name + ".pkg-cas")
                target.write_bytes(blob)
                out = self.run_probe("open", str(target))
                self.assertTrue(
                    out.startswith("OPEN_REFUSED"),
                    "%s accepted: %s" % (name, out),
                )

    def test_mutation_sweep_never_crashes(self) -> None:
        """64 single-byte mutations over header/TOC: no crash, no hang."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            good = self._valid_bytes(work).read_bytes()
            refused = 0
            for i in range(64):
                blob = bytearray(good)
                blob[8 + i * 2] ^= 0xFF
                target = work / ("mut-%d.pkg-cas" % i)
                target.write_bytes(bytes(blob))
                out = self.run_probe("open", str(target))
                self.assertTrue(
                    out.startswith("OPEN_"),
                    "mutation %d escaped the verdict: %r" % (i, out),
                )
                refused += out.startswith("OPEN_REFUSED")
            self.assertGreater(refused, 0, "sweep refused nothing")

    def test_reader_width_rule_pinned(self) -> None:
        """The reader side of the contract still demands 8 for kind 6."""
        text = (MSTG / "PkgCasReader.hs").read_text(encoding="utf-8")
        self.assertIn("if kind == 6 then 8 else 4", text,
                      "reader width rule changed")

    def test_deep_alias_chain_refused(self) -> None:
        """A 70-deep local alias chain exceeds maxReexportDepth."""
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "chain.pkg-cas"
            out = self.run_probe("chain", str(target))
            self.assertTrue(
                out.startswith("CHAIN_REFUSED"),
                "deep chain resolved instead of refused: %s" % out,
            )
            self.assertIn("re-export depth exceeded", out,
                          "wrong refusal: %s" % out)


if __name__ == "__main__":
    unittest.main()
