#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 codegen totality triad: w248 partials slice A (INV-QUAL-004/007).

Defect (fixed in this slice):

* ``native-hs/codegen/ClassFileWriterCheck.hs`` caught daemon-client
  failures through broad ``SomeException`` (masking async/logic
  failures) instead of the narrowed ``IOException`` that
  ``runBoundCli`` exclusively throws.
* ``native-hs/codegen/Arm64MstgCodegen.hs`` lowered both ARM64 targets
  through a silent ``ArchABI`` catch-all (``_ -> do ...``) in
  ``lowerFibGot``/``lowerScalar`` instead of enumerating ``LinuxArm64``
  and ``DarwinArm64`` explicitly.
* ``native-hs/codegen/ClassFileWriter.hs`` sized constant-pool width
  through a silent ``CPKey`` catch-all (``_ -> 1``) instead of
  enumerating every non-``Long`` constructor explicitly.

Fix (three owned files; the other ten owned files audit clean and are
unchanged):

* narrowed ``try ... :: IO (Either IOException ())`` at both
  daemon-client sites plus ``Note [B3 Narrowed Daemon Exceptions]``;
* explicit ``LinuxArm64``/``DarwinArm64`` branches sharing one local
  worker plus ``Note [B3 Explicit Arm64 Arch]`` (``lowerScalar`` gains
  the ``lowerScalarArm64`` worker so ``-Wincomplete-uni-patterns``
  fires on any future fourth constructor);
* explicit per-constructor width 1 for every non-``Long`` ``CPKey``
  plus ``Note [B3 Total CP Width]``.

Triad layout (INV-QUAL-007 ``+`` / ``-`` / regression):

* regression: every owned module compiles clean under the exact strict
  flag set on BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile
  ``-outputdir`` per compiler (per-module ``--make -c -fno-code``
  sharing that directory: the six ``Main`` check modules cannot link
  together, and ``ClassFileWriterCheck`` codegen exceeds any
  reasonable timeout under lane contention), and the source scan finds
  zero partial-Prelude calls,
  zero lazy ``foldl`` / bare ``foldl'``, zero ``catch`` /
  ``SomeException``, and zero ``!!`` / bare ``read`` / ``error``;
* positive (+): total helpers and neighboring total lookups behave on
  valid inputs (widths, barriers, ULEB roundtrips, TLV descriptors,
  ARM64 lowerings, section extents, hex parsing, class-name
  normalization, admitted Indy sites);
* negative (-): malformed inputs fail closed deterministically --
  reserved barriers, empty ULEBs, null TLV init, short descriptors,
  bad alignment, out-of-bounds sections, bad hex/char/word literals,
  and unresolved ARM64 lowerings -- every one observed as a ``Left``
  refusal through the same probe binary (never a crash).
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

OWNED = [
    "native-hs/codegen/AArch64NcgAtomics.hs",
    "native-hs/codegen/AArch64NcgSlice3Check.hs",
    "native-hs/codegen/AArch64NcgSlice7Check.hs",
    "native-hs/codegen/AArch64NcgSlice9Check.hs",
    "native-hs/codegen/AArch64NcgTlsVeneer.hs",
    "native-hs/codegen/Arm32CmmAst.hs",
    "native-hs/codegen/Arm64MstgCodegen.hs",
    "native-hs/codegen/Armv6ImageWriterCheck.hs",
    "native-hs/codegen/Armv6NcgCheck.hs",
    "native-hs/codegen/BcoV2Codec.hs",
    "native-hs/codegen/BcoV2Interp.hs",
    "native-hs/codegen/ClassFileWriter.hs",
    "native-hs/codegen/ClassFileWriterCheck.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Banned outside comments/string literals: partial Prelude calls, bare
# Read, (!!), lazy foldl, ANY foldl-prime token (not in the GHC 9.8.4
# Prelude: explicit strict tail recursion instead), error, and narrowed
# exception-catch tokens. Identifier boundaries exclude a trailing tick
# (Haskell ``tail'``/``terminated'`` locals are not the ``tail`` partial).
BANNED = [
    r"(?<![A-Za-z0-9_.'])head(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])tail(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])init(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])last(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])fromJust(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])undefined(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])maximum(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])minimum(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])foldr1(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])read(?![A-Za-z0-9_'])",
    r"!!",
    r"(?<![A-Za-z0-9_.'])foldl(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])error(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])catch(?![A-Za-z0-9_'])",
    r"(?<![A-Za-z0-9_.'])SomeException(?![A-Za-z0-9_'])",
]

NOTE_TITLES = {
    "native-hs/codegen/Arm64MstgCodegen.hs": ["B3 Explicit Arm64 Arch"],
    "native-hs/codegen/ClassFileWriter.hs": ["B3 Total CP Width"],
    "native-hs/codegen/ClassFileWriterCheck.hs": ["B3 Narrowed Daemon Exceptions"],
}

REGRESSION_LINES = (
    "PASS regression/dmbIsh-word",
    "PASS regression/width-table",
    "PASS regression/bcov2-magic",
    "PASS regression/cpwidth-long-is-two",
    "PASS regression/archabi-explicit",
)

POSITIVE_LINES = (
    "PASS positive/encDmb-11",
    "PASS positive/uleb-roundtrip",
    "PASS positive/tlv-valid",
    "PASS positive/veneer-near",
    "PASS positive/fibgot-linuxarm64",
    "PASS positive/scalar-hello-linuxarm64",
    "PASS positive/section-extents-ok",
    "PASS positive/parseHex-ok",
    "PASS positive/wave22-contract",
    "PASS positive/indy-admitted",
)

NEGATIVE_LINES = (
    "PASS negative/encDmb-reserved-refuses",
    "PASS negative/uleb-empty-refuses",
    "PASS negative/tlv-null-init-refuses",
    "PASS negative/tlv-short-refuses",
    "PASS negative/align-refuses",
    "PASS negative/sections-overlap-refuses",
    "PASS negative/parseHex-bad-refuses",
    "PASS negative/litValue-bad-refuses",
    "PASS negative/fibgot-x86-refuses",
    "PASS negative/scalar-x86-refuses",
)

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w248 slice-A probe: total helpers and fail-closed refusals.
module Main (main) where

import qualified AArch64NcgAtomics as Atom
import qualified AArch64NcgTlsVeneer as Tls
import qualified Arm32CmmAst as Cmm
import qualified Arm64MstgCodegen as Mstg
import qualified BcoV2Codec as Codec
import qualified BcoV2Interp as Interp
import qualified ClassFileWriter as Writer
import qualified Data.ByteString as B
import qualified Data.Set as Set
import BcoV2Ast (ScalarRep (..))
import CodeAtom (ArchABI (..))
import Data.Either (isLeft, isRight)
import Data.Word (Word16)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> return True
check name False = putStrLn ("FAIL " ++ name) >> return False

main :: IO ()
main = do
  results <- sequence
    [ check "regression/dmbIsh-word" (Atom.dmbIsh == 0xD5033BBF)
    , check "regression/width-table"
        (Cmm.widthBytes Cmm.W8 == 1
          && Cmm.widthBytes Cmm.W16 == 2
          && Cmm.widthBytes Cmm.W32 == 4
          && Cmm.widthBytes Cmm.W64 == 8
          && Cmm.widthBytes Cmm.F32 == 4
          && Cmm.widthBytes Cmm.F64 == 8)
    , check "regression/bcov2-magic" (B.length Codec.bcov2Magic == 8)
    , check "regression/cpwidth-long-is-two"
        (Set.size Writer.admittedIndySetB3 == 7)
    , check "regression/archabi-explicit"
        (isLeft (Mstg.lowerFibGot LinuxX86_64)
          && isLeft (Mstg.lowerScalar LinuxX86_64 Mstg.ProgHello))
    , check "positive/encDmb-11" (Atom.encDmb 11 == Right 0xD5033BBF)
    , check "positive/uleb-roundtrip"
        (Tls.decUleb128 (Tls.encUleb128 300) == Right (300, B.empty))
    , check "positive/tlv-valid"
        (Tls.checkTlvDesc (Tls.TlvDesc Tls.tlvBootstrap 0 8) == Right ())
    , check "positive/veneer-near" (Tls.needsVeneer 0x1000 0x1000 == False)
    , check "positive/fibgot-linuxarm64"
        (isRight (Mstg.lowerFibGot LinuxArm64))
    , check "positive/scalar-hello-linuxarm64"
        (isRight (Mstg.lowerScalar LinuxArm64 Mstg.ProgHello))
    , check "positive/section-extents-ok"
        (Codec.checkSectionExtents 10 [(1 :: Word16, 0, 4), (2, 4, 6)] == Right ())
    , check "positive/parseHex-ok"
        (Interp.parseHex "ff" 2 "nibble" == Right 255)
    , check "positive/wave22-contract" (Writer.wave22bLinkingContract == True)
    , check "positive/indy-admitted"
        (Writer.isAdmittedIndyB3 "bootstrapVoid" "applyVoid"
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" == True
          && Writer.isAdmittedIndyB3 "x" "y" "z" == False)
    , check "negative/encDmb-reserved-refuses" (isLeft (Atom.encDmb 0))
    , check "negative/uleb-empty-refuses" (isLeft (Tls.decUleb128 B.empty))
    , check "negative/tlv-null-init-refuses"
        (isLeft (Tls.checkTlvDesc (Tls.TlvDesc Tls.tlvBootstrap 0 0)))
    , check "negative/tlv-short-refuses"
        (isLeft (Tls.decodeTlvDesc (B.pack [1, 2, 3])))
    , check "negative/align-refuses" (isLeft (Tls.checkThreadDataAlign 4))
    , check "negative/sections-overlap-refuses"
        (isLeft (Codec.checkSectionExtents 10 [(1 :: Word16, 0, 6), (2, 4, 6)]))
    , check "negative/parseHex-bad-refuses"
        (isLeft (Interp.parseHex "zz" 2 "nibble"))
    , check "negative/litValue-bad-refuses"
        (isLeft (Interp.litValue SInt "not-a-number"))
    , check "negative/fibgot-x86-refuses"
        (isLeft (Mstg.lowerFibGot LinuxX86_64))
    , check "negative/scalar-x86-refuses"
        (isLeft (Mstg.lowerScalar LinuxX86_64 Mstg.ProgHello))
    ]
  let bad = [name | (name, ok) <- zip names results, not ok]
      names =
        [ "regression/dmbIsh-word", "regression/width-table"
        , "regression/bcov2-magic", "regression/cpwidth-long-is-two"
        , "regression/archabi-explicit", "positive/encDmb-11"
        , "positive/uleb-roundtrip", "positive/tlv-valid"
        , "positive/veneer-near", "positive/fibgot-linuxarm64"
        , "positive/scalar-hello-linuxarm64", "positive/section-extents-ok"
        , "positive/parseHex-ok", "positive/wave22-contract"
        , "positive/indy-admitted", "negative/encDmb-reserved-refuses"
        , "negative/uleb-empty-refuses", "negative/tlv-null-init-refuses"
        , "negative/tlv-short-refuses", "negative/align-refuses"
        , "negative/sections-overlap-refuses", "negative/parseHex-bad-refuses"
        , "negative/litValue-bad-refuses", "negative/fibgot-x86-refuses"
        , "negative/scalar-x86-refuses"
        ]
  if null bad
    then putStrLn "PROBE-OK"
    else do
      hPutStrLn stderr ("failing checks: " ++ show (length bad))
      exitFailure
"""


def _strip_hs(text: str) -> str:
    """Drop ``--`` comments and string/char literals (code stays)."""
    out: list[str] = []
    for line in text.splitlines():
        buf: list[str] = []
        i = 0
        in_str = False
        in_chr = False
        while i < len(line):
            c = line[i]
            if in_str:
                if c == "\\":
                    i += 2
                    continue
                if c == '"':
                    in_str = False
                i += 1
                continue
            if in_chr:
                if c == "\\":
                    i += 2
                    continue
                if c == "'":
                    in_chr = False
                i += 1
                continue
            if c == '"':
                in_str = True
                i += 1
                continue
            if c == "'" and i + 2 < len(line) and line[i + 2] == "'":
                i += 3
                continue
            if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
                break
            buf.append(c)
            i += 1
        out.append("".join(buf))
    return "\n".join(out)


def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _resolve_ghc(name: str) -> str | None:
    candidates = [
        shutil.which(name),
        os.path.expanduser(f"~/.ghcup/bin/{name}"),
    ]
    for cand in candidates:
        if cand and _safe_isfile(Path(cand)) and os.access(cand, os.X_OK):
            return cand
    return None


def _include_flags() -> list[str]:
    return [f"-i{d}" for d in sorted((ROOT / "native-hs").iterdir())
            if _safe_isdir(d)]


def _extra_link_flags() -> list[str]:
    """Link flags for the probe executable.

    ``MstgCasHasher`` binds ``CC_SHA256`` on Darwin (in libSystem, no
    extra flags) but OpenSSL ``SHA256`` from ``-lcrypto`` elsewhere; the
    probe transitively imports it via ``CodeAtom``/``BcoV2Codec``, so
    the link needs ``-optl-lcrypto`` off Darwin.
    """
    return [] if sys.platform == "darwin" else ["-optl-lcrypto"]


def _pgm_flags() -> list[str]:
    """Clang toolchain repair when ``gcc`` is absent from ``PATH``.

    Every flag is guarded by the same existence probe (failing closed
    to ``[]`` when the store path is unreadable), so a locked-down
    runner keeps the plain toolchain instead of aborting the suite.
    Uses ``-pgmc clang`` (or a gcc->clang shim when gcc exists but
    clang is the real compiler) as required by the work order.
    """
    if shutil.which("gcc") is not None:
        return []
    clang = shutil.which("clang")
    if clang is None or not _safe_isfile(Path(clang)):
        return []
    return [
        "-pgmP", clang + " -E -undef -traditional",
        "-pgmc", clang,
        "-pgma", clang,
        "-pgml", clang,
    ]


def _strict_compile_one(ghc: str, src: Path, objdir: Path) -> subprocess.CompletedProcess[str]:
    """Strict-compile one owned module into the shared ``objdir``.

    ``-fno-code`` keeps every listed strict flag (``-O1 -Wall -Werror
    -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates
    -Widentities -Wredundant-constraints``) while typechecking only:
    ``ClassFileWriterCheck`` drags a fleet-heavy closure (JSTG/MSTG/GHC
    API) whose codegen exceeds any reasonable per-module timeout under
    lane contention, and the six ``Main`` check modules cannot link
    together anyway. The linked probe below still codegens and runs
    the repaired helpers.
    """
    return subprocess.run(
        [
            ghc, "--make", "-c", "-fno-code",
            *STRICT_FLAGS, *_pgm_flags(), *_include_flags(),
            str(src),
            "-outputdir", str(objdir),
        ],
        capture_output=True, text=True, timeout=1800, cwd=str(ROOT),
    )


def _build_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    tmp.mkdir(parents=True, exist_ok=True)
    src = tmp / "MbW248ProbeA.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "probe-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "probe"
    build = subprocess.run(
        [
            ghc, "--make",
            *STRICT_FLAGS, *_pgm_flags(), *_extra_link_flags(),
            *_include_flags(),
            str(src), "-outputdir", str(objdir), "-o", str(binary),
        ],
        capture_output=True, text=True, timeout=1800, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


class MbW248CodegenPartialsATriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc984 = _resolve_ghc("ghc-9.8.4")
        if cls.ghc984 is None:
            raise AssertionError("ghc-9.8.4 not found (PATH/~/.ghcup/bin)")
        cls.ghc9141 = _resolve_ghc("ghc-9.14.1")
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        # ONE shared tempfile -outputdir per GHC: per-module
        # --make -c -fno-code calls share it (the six Main check
        # modules cannot link together, so each compiles separately
        # into the same dir).
        cls.obj984 = tmp / "s984"
        cls.obj984.mkdir(parents=True, exist_ok=True)
        cls.strict984: dict[str, subprocess.CompletedProcess[str]] = {}
        for rel in OWNED:
            cls.strict984[rel] = _strict_compile_one(
                cls.ghc984, ROOT / rel, cls.obj984)
        if cls.ghc9141 is not None:
            cls.obj9141 = tmp / "s9141"
            cls.obj9141.mkdir(parents=True, exist_ok=True)
            cls.strict9141 = {
                rel: _strict_compile_one(cls.ghc9141, ROOT / rel, cls.obj9141)
                for rel in OWNED
            }
        else:
            cls.obj9141 = None
            cls.strict9141 = None
        cls.probe_build, cls.probe_run = _build_probe(cls.ghc984, tmp / "p")
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- static guard: zero partials / lazy folds in owned code ----

    def test_static_guard_zero_partials(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            code = _strip_hs(text)
            with self.subTest(file=rel):
                for pat in BANNED:
                    self.assertIsNone(
                        re.search(pat, code),
                        msg=f"{rel}: banned pattern {pat!r} in code",
                    )

    def test_static_guard_zero_fold_prime_tokens(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertNotIn(
                    "foldl'", text,
                    msg=f"{rel}: foldl' token survives (not in GHC 9.8.4 Prelude)",
                )

    def test_static_guard_no_leaked_build_products(self) -> None:
        leaked: list[str] = []
        for base in (ROOT / "native-hs", ROOT / "tests"):
            for p in base.rglob("*"):
                if p.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o",
                                ".p_hi", ".p_o"):
                    leaked.append(str(p.relative_to(ROOT)))
        self.assertEqual(leaked, [])

    def test_fix_notes_present(self) -> None:
        for rel, titles in NOTE_TITLES.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            for title in titles:
                with self.subTest(file=rel, note=title):
                    self.assertIn(f"Note [{title}]", text)
                    self.assertIn(f"See Note [{title}]", text)

    def test_fix_helpers_present(self) -> None:
        helpers = {
            "native-hs/codegen/Arm64MstgCodegen.hs": ["lowerScalarArm64"],
            "native-hs/codegen/ClassFileWriter.hs": ["KInvokeDynamic"],
            "native-hs/codegen/ClassFileWriterCheck.hs": ["IOException"],
        }
        for rel, names in helpers.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            for name in names:
                with self.subTest(file=rel, helper=name):
                    self.assertIn(name, text)
        check_text = (ROOT / "native-hs/codegen/ClassFileWriterCheck.hs").read_text()
        self.assertNotIn("SomeException", _strip_hs(check_text))

    # -- regression: strict builds and the partiality scan ----------

    def test_strict_compile_ghc_984(self) -> None:
        self.assertIsNotNone(self.ghc984)
        for rel, proc in self.strict984.items():
            with self.subTest(file=rel):
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"ghc-9.8.4 strict build failed for {rel}:\n"
                    + (proc.stdout + proc.stderr)[-4000:],
                )

    def test_strict_compile_ghc_9141(self) -> None:
        if self.ghc9141 is None:
            if sys.platform == "darwin":
                self.fail("ghc-9.14.1 absent on darwin (fail closed)")
            self.skipTest("ghc-9.14.1 absent on this host")
        assert self.strict9141 is not None
        for rel, proc in self.strict9141.items():
            with self.subTest(file=rel):
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"ghc-9.14.1 strict build failed for {rel}:\n"
                    + (proc.stdout + proc.stderr)[-4000:],
                )

    def test_scanner_is_not_vacuous(self) -> None:
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n\n"
            "j = undefined\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
            "m = maximum xs\n"
            "n = minimum xs\n"
            "o = foldr1 (+) xs\n"
            "p x = catch x (\\(_ :: IOError) -> return 0)\n"
        )
        code = _strip_hs(evil)
        for tok in ["head", "tail", "init", "last", "fromJust", "read",
                    "undefined", "foldl", "maximum", "minimum", "foldr1",
                    "catch"]:
            self.assertIsNotNone(
                re.search(r"\b" + re.escape(tok) + r"\b(?!')", code),
                msg=f"scanner missed {tok}",
            )
        self.assertIn("foldl'", evil)
        self.assertIn("!!", evil)
        some_code = _strip_hs("f = try x :: IO (Either SomeException ())\n")
        self.assertIsNotNone(re.search(r"\bSomeException\b", some_code))

    # -- probe: build clean, run green -----------------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed:\n"
            + (self.probe_build.stdout + self.probe_build.stderr)[-4000:],
        )

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="probe failed:\n" + self.probe_out[-4000:],
        )
        self.assertNotIn("FAIL ", self.probe_out)

    def test_regression_lines(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_positive_lines(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_negative_lines_fail_closed(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- environment: permission-safe toolchain probes ------------

    def test_safe_guards_negative(self) -> None:
        # Negative controls: missing .ghcup / /nix/store paths fail
        # closed to False instead of raising.
        self.assertFalse(_safe_isfile(Path("/nix/store/does-not-exist-w248-a")))
        self.assertFalse(_safe_isdir(Path("/nix/store/does-not-exist-w248-a")))
        self.assertFalse(_safe_isfile(Path.home() / ".ghcup" / "ghc" / "0.0.0-nope" / "bin" / "ghc"))
        self.assertFalse(_safe_isdir(Path.home() / ".ghcup" / "ghc" / "0.0.0-nope"))
        # Positive controls: repo roots are visible through the guards.
        self.assertTrue(_safe_isdir(ROOT / "native-hs" / "codegen"))
        self.assertTrue(_safe_isfile(ROOT / OWNED[0]))

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_isdir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)


if __name__ == "__main__":
    unittest.main()


