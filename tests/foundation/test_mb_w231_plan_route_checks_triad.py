#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 231 triad: strict totality + GHC 9.8.4/9.14 compilation audit.

Owned ``native-hs/plan/`` files (mstg-multibackend, INV-QUAL-004):

* ``CharChrRouteCheck.hs``
* ``DoubleAddLiteralRouteCheck.hs``
* ``DoubleDivLiteralRouteCheck.hs``
* ``DoubleMulLiteralRouteCheck.hs``
* ``DoubleSubLiteralRouteCheck.hs``
* ``FloatAddLiteralRouteCheck.hs``
* ``FloatDivLiteralRouteCheck.hs``
* ``FloatMulLiteralRouteCheck.hs``
* ``FloatSubLiteralRouteCheck.hs``
* ``FpAbsRouteCheck.hs``
* ``FpBitcastRouteCheck.hs``
* ``FpCompareCaseRouteCheck.hs``

Audit verdict (INV-QUAL-004): no owned file contains a bare ``foldl'``
(and no ``import qualified Data.List (foldl')``), no lazy ``foldl``,
no ``(!!)``, and no real partial Prelude calls
(``head``/``tail``/``init``/``last``/``fromJust``/``read``) — the only
matches are English words inside ``--`` comments. The strict
``-Wall -Werror`` gate is what actually failed: six files were red on
BOTH GHC 9.8.4 and GHC 9.14 with identical diagnostics, fixed here with
no behavior change:

* ``DoubleAddLiteralRouteCheck``: dropped dead
  ``import Control.Monad (unless)``, wildcarded the unused ``ast`` in
  ``unique``, renamed the ``expectedCode`` parameter shadowing the
  top-level ``literal`` builder to ``litBits``;
* ``DoubleMulLiteralRouteCheck``: dropped dead ``unless`` import,
  ``litBits`` rename;
* ``FloatAddLiteralRouteCheck`` / ``FloatMulLiteralRouteCheck``:
  dropped dead ``unless`` import, wildcarded the unused ``ast``;
* ``DoubleDivLiteralRouteCheck`` / ``DoubleSubLiteralRouteCheck``:
  ``litBits`` rename only.

The other six files (``CharChr``, ``FloatDiv``, ``FloatSub``,
``FpAbs``, ``FpBitcast``, ``FpCompareCase``) were already strict-clean;
``FpCompareCaseRouteCheck`` keeps its ``unless`` import because its
``main`` uses it.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), the ``litBits``
  / ``Right _`` / dead-import hygiene pins, strict ``-Wall -Werror``
  compilation of all 12 modules on BOTH GHC 9.8.4 and GHC 9.14 (shared
  tempdir ``-outputdir``/``-hidir``/``-odir``), zero ``.hi``/``.o``
  objects and zero linked (Mach-O/ELF) binaries under ``native-hs/``,
  plus a runnable probe pinning exact plan shapes (code lengths, key
  ops, admission gates, slot layouts) for every owned lane;
* positive (+): Python mirror of the literal-bits spelling gate
  agreeing with the Haskell boundary (1.0 / maxFinite / negative-zero
  for both widths), and probe admission of every valid canonical,
  boundary, and alternate-operand worker;
* negative (-): mirror refusal of short/long/non-hex spellings, probe
  refusal of malformed bit strings, phantom primops, wrong
  representations, arity-mismatched workers, conflicting typed/raw
  inputs, plus detector fixtures refusing bare-partial spellings.

Known gap (documented, not pinned): the ``FloatAdd``/``FloatMul``
typed routes admit at projector level, but two shared-registration
cases each fail today (``legacy raw classifier does not claim the new
literal family``, ``wrong operation remains outside route``). The probe
asserts only the projector-level admission that holds; the failing
cases belong to the lane-registration owner, not this totality wave.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

OWNED = [
    "CharChrRouteCheck.hs",
    "DoubleAddLiteralRouteCheck.hs",
    "DoubleDivLiteralRouteCheck.hs",
    "DoubleMulLiteralRouteCheck.hs",
    "DoubleSubLiteralRouteCheck.hs",
    "FloatAddLiteralRouteCheck.hs",
    "FloatDivLiteralRouteCheck.hs",
    "FloatMulLiteralRouteCheck.hs",
    "FloatSubLiteralRouteCheck.hs",
    "FpAbsRouteCheck.hs",
    "FpBitcastRouteCheck.hs",
    "FpCompareCaseRouteCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/plan", "-inative-hs/jstg",
    "-inative-hs/driver", "-inative-hs/codegen",
]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (PLAN / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _safe_isfile(path: Path) -> bool:
    """Guarded is_file: every .ghcup//nix/store probe fails closed."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Guarded is_dir: every .ghcup//nix/store probe fails closed."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(base: str, pattern: str) -> list[Path]:
    try:
        return sorted(Path(base).glob(pattern))
    except OSError:
        return []


def _version_of(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=120,
        )
    except OSError:
        return None
    except subprocess.SubprocessError:
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.strip()


def _first_ghc(candidates: list[str], prefix: str) -> str | None:
    for cand in candidates:
        if not cand:
            continue
        if not _safe_isfile(Path(cand)):
            continue
        version = _version_of(cand)
        if version is not None and version.startswith(prefix):
            return cand
    return None


def find_ghc914() -> str | None:
    """Locate a GHC 9.14; None when unavailable here."""
    cands: list[str] = [os.environ.get("PINNED_GHC914", "")]
    home = Path.home()
    cands.append(str(home / ".ghcup" / "ghc" / "9.14.1" / "bin" / "ghc"))
    try:
        cands.extend(
            str(p) for p in _safe_glob("/nix/store", "*ghc-jvm-native-oracle-9.14/bin/ghc")
        )
    except OSError:
        pass
    for tool in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(tool)
        if found:
            cands.append(found)
    return _first_ghc(cands, "9.14")


def find_ghc984() -> str | None:
    """Locate a GHC 9.8.4; None when unavailable here."""
    cands: list[str] = [os.environ.get("PINNED_GHC984", "")]
    home = Path.home()
    cands.append(str(home / ".ghcup" / "ghc" / "9.8.4" / "bin" / "ghc"))
    try:
        cands.extend(str(p) for p in _safe_glob("/nix/store", "*ghc-9.8.4*/bin/ghc"))
    except OSError:
        pass
    for tool in ("ghc-9.8.4", "ghc-9.8"):
        found = shutil.which(tool)
        if found:
            cands.append(found)
    return _first_ghc(cands, "9.8")


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: every owned module is `module Main`, so
    # no two owned files may share one --make closure.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/plan/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


# ---------------------------------------------------------------------------
# Python mirrors of the literal-bits spelling gate.
# ---------------------------------------------------------------------------

_HEXDIGITS = frozenset("0123456789abcdefABCDEF")


def mirror_literal_bits(text: str, width: int) -> bool:
    """Mirror of the literal projectors' hexadecimal spelling gate.

    Double lanes demand exactly 16 hex digits, float lanes exactly 8.
    """
    return len(text) == width and all(c in _HEXDIGITS for c in text)


# Mach-O/ELF magic: a linked build product. Repo-owned +x scripts and
# tools are text and never match; out of scope, never touched.
_BINARY_MAGICS = (
    b"\xca\xfe\xba\xbe",
    b"\xfe\xed\xfa\xce",
    b"\xfe\xed\xfa\xcf",
    b"\xce\xfa\xed\xfe",
    b"\xcf\xfa\xed\xfe",
    b"\x7fELF",
)


def _is_binary_product(path: Path) -> bool:
    try:
        with open(path, "rb") as fh:
            head = fh.read(4)
    except OSError:
        return False
    return head in _BINARY_MAGICS


def stray_products() -> list[str]:
    """Zero .hi/.o under native-hs/, and zero linked binary products."""
    strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
    strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
    strays += [str(p) for p in (ROOT / "native-hs").rglob("*.dyn_hi")]
    strays += [str(p) for p in (ROOT / "native-hs").rglob("*.dyn_o")]
    try:
        entries = list((ROOT / "native-hs").rglob("*"))
    except OSError:
        entries = []
    for p in entries:
        try:
            if not p.is_file():
                continue
        except OSError:
            continue
        if _is_binary_product(p):
            strays.append(str(p))
    return sorted(set(strays))


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
    if ghc is not None:
        try:
            ghc_dir = str(Path(ghc).parent)
            if _safe_isdir(Path(ghc_dir)):
                env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
        except OSError:
            pass
    return env


def _gcc_works(env: dict[str, str]) -> bool:
    """True only when ``gcc`` compiles AND assembles.

    A ``--version`` check is not enough: the failing phase inside
    ``nix develop`` is the assembler, so probe it with a real
    ``-c`` compile of an empty translation unit.
    """
    try:
        with tempfile.TemporaryDirectory(prefix="w231-gccprobe-") as tmp:
            src = Path(tmp) / "probe.c"
            obj = Path(tmp) / "probe.o"
            try:
                src.write_text("int w231_probe(void){return 0;}\n", encoding="utf-8")
            except OSError:
                return False
            proc = subprocess.run(
                ["gcc", "-x", "c", "-c", str(src), "-o", str(obj)],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                text=True,
                timeout=120,
                env=env,
                cwd=str(ROOT),
            )
    except OSError:
        return False
    except subprocess.SubprocessError:
        return False
    return proc.returncode == 0


def _ensure_working_gcc(env: dict[str, str], shimdir: str) -> dict[str, str]:
    """Prepend a working ``gcc`` when the ambient one is a dead shim.

    Inside ``nix develop`` ``/usr/bin/gcc`` may resolve but cannot run,
    so GHC fails with ``tool 'gcc' not found`` in its link phase. A
    ``gcc`` symlink to the ambient ``cc``/``clang`` restores the link;
    when ``gcc`` already runs, PATH is untouched.
    """
    if _gcc_works(env):
        return env
    cc = shutil.which("cc") or shutil.which("clang")
    if cc is None:
        return env
    try:
        Path(shimdir).mkdir(parents=True, exist_ok=True)
        link = Path(shimdir) / "gcc"
        if not _safe_isfile(link):
            try:
                link.symlink_to(cc)
            except FileExistsError:
                pass
        env = dict(env)
        env["PATH"] = shimdir + ":" + env.get("PATH", "")
    except OSError:
        pass
    return env


def build_and_run_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W231Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w231probe")
    env = _ensure_working_gcc(base_env(), str(Path(workdir) / "shim"))
    build = subprocess.run(
        [ghc, "--make", "-O0", *STRICT_FLAGS, *INCLUDES,
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )
    if build.returncode != 0:
        return build
    return subprocess.run(
        [exe],
        cwd=str(ROOT),
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    "r-dbl-add-exact",
    "r-dbl-div-exact",
    "r-dbl-mul-exact",
    "r-dbl-sub-exact",
    "r-flt-add-exact",
    "r-flt-div-exact",
    "r-flt-mul-exact",
    "r-flt-sub-exact",
    "r-abs-double-mask",
    "r-bitcast-d2w64",
    "r-bitcast-f2w32",
    "r-cmp-float-lt",
    "r-cmp-double-lt",
    "r-chr-exact",
    "p-dbl-add-negzero",
    "p-dbl-mul-maxfinite-left",
    "p-flt-add-negzero",
    "p-flt-sub-negzero",
    "p-abs-float",
    "p-bitcast-w32f",
    "p-cmp-float-eq",
    "n-dbl-15digit-refuses",
    "n-flt-7digit-refuses",
    "n-dbldiv-phantom-refuses",
    "n-fltadd-phantom-refuses",
    "n-abs-wrongrep-refuses",
    "n-bitcast-wrongrep-refuses",
    "n-chr-ord-refuses",
    "n-dbl-route-phantom-outside",
    "n-cmp-unsupported-outside",
    "n-cmp-raw-legacy-outside",
]


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            (_version_of(ghc914) or "").startswith("9.14"),
            f"9.14 gate ran on {_version_of(ghc914)}",
        )
        self.assertTrue(
            (_version_of(ghc984) or "").startswith("9.8"),
            f"9.8 gate ran on {_version_of(ghc984)}",
        )

    def test_all_twelve_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w231-strict-{tag}-") as out:
                for target in OWNED:
                    with self.subTest(ghc=tag, target=target):
                        proc = run_ghc_strict(ghc, out, target)
                        self.assertEqual(
                            proc.returncode, 0,
                            f"strict compile of {target} failed on GHC {tag}:\n"
                            f"{proc.stderr[-4000:]}",
                        )

    def test_no_hi_o_executables_under_native_hs(self) -> None:
        self.assertEqual(stray_products(), [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [], f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [], f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_shadowing_fix_litbits_present(self) -> None:
        for name in (
            "DoubleAddLiteralRouteCheck.hs",
            "DoubleDivLiteralRouteCheck.hs",
            "DoubleMulLiteralRouteCheck.hs",
            "DoubleSubLiteralRouteCheck.hs",
        ):
            code = _code(name)
            self.assertIn("expectedCode literalFirst litBits", code,
                          f"lost litBits fix in {name}")
            self.assertNotIn("expectedCode literalFirst literal", code,
                             f"shadowing binding back in {name}")
            # The top-level literal document builder keeps its name.
            self.assertIn("literal :: String -> JVal", code, name)

    def test_unused_binding_fix_wildcard_present(self) -> None:
        for name in (
            "DoubleAddLiteralRouteCheck.hs",
            "FloatAddLiteralRouteCheck.hs",
            "FloatMulLiteralRouteCheck.hs",
        ):
            code = strip_noise(_code(name))
            self.assertIn("(Right _, Right (UniqueAdmitted plan))", code, name)
            self.assertNotIn("(Right ast, Right (UniqueAdmitted plan))", code, name)

    def test_dead_unless_import_stays_out(self) -> None:
        for name in (
            "DoubleAddLiteralRouteCheck.hs",
            "DoubleMulLiteralRouteCheck.hs",
            "FloatAddLiteralRouteCheck.hs",
            "FloatMulLiteralRouteCheck.hs",
        ):
            self.assertNotIn("import Control.Monad (unless)", _code(name), name)
        # FpCompareCaseRouteCheck is the one owned file whose main uses
        # unless, so its import is load-bearing and must stay.
        self.assertIn("import Control.Monad (unless)",
                      _code("FpCompareCaseRouteCheck.hs"))

    def test_total_idioms_present(self) -> None:
        for name in OWNED:
            if name == "CharChrRouteCheck.hs":
                # CharChr routes JVal documents directly through the
                # dispatcher; every other check decodes through readAstDoc.
                self.assertIn("routeWorker wanted spec",
                              strip_noise(_code(name)), name)
                continue
            code = strip_noise(_code(name))
            self.assertIn("readAstDoc", code, f"lost total decode in {name}")
        for name, needle in (
            ("CharChrRouteCheck.hs", "refused (Left message) = not (null message)"),
            ("DoubleAddLiteralRouteCheck.hs", "isLeft (projectDoubleAddPlan"),
            ("FpCompareCaseRouteCheck.hs", "unless (null failed)"),
            ("FpAbsRouteCheck.hs", "outside (Right OutsideNativeIR) = True"),
        ):
            self.assertIn(needle, _code(name), f"lost total shape in {name}")


class PositiveTests(unittest.TestCase):
    """Positive (+) leg: valid boundary inputs admit."""

    def test_mirror_bits_accepts_canonical_spellings(self) -> None:
        for text, width in (
            ("3ff0000000000000", 16),
            ("3ff8000000000000", 16),
            ("7fefffffffffffff", 16),
            ("8000000000000000", 16),
            ("0000000000000000", 16),
            ("8000000000000001", 16),
            ("3f800000", 8),
            ("40000000", 8),
            ("3fc00000", 8),
            ("7f7fffff", 8),
            ("80000000", 8),
            ("00000000", 8),
        ):
            with self.subTest(text=text):
                self.assertTrue(mirror_literal_bits(text, width), text)

    def test_canonical_workers_present_in_checks(self) -> None:
        for name, needle in (
            ("DoubleAddLiteralRouteCheck.hs", '"rawAddOne" "b7"'),
            ("DoubleDivLiteralRouteCheck.hs", '"rawDivByOneAndHalf" "b7"'),
            ("DoubleMulLiteralRouteCheck.hs", '"rawMulOneAndHalf" "b7"'),
            ("DoubleSubLiteralRouteCheck.hs", '"rawSubByOneAndHalf" "b7"'),
            ("FloatAddLiteralRouteCheck.hs", '"rawAddOne" "b7" "3f800000"'),
            ("FloatDivLiteralRouteCheck.hs", '"rawDivByTwo" "b7"'),
            ("FloatMulLiteralRouteCheck.hs", '"rawMulHalf" "b7"'),
            ("FloatSubLiteralRouteCheck.hs", '"rawSubByTwo" "b7"'),
            ("FpAbsRouteCheck.hs", '("fabsDouble#", "double", "double")'),
            ("FpBitcastRouteCheck.hs", '("castDoubleToWord64#", "double", "word64")'),
            ("FpCompareCaseRouteCheck.hs", '"rawFloatLtCase" "float" "ltFloat#"'),
            ("CharChrRouteCheck.hs", '(docFor "chr#")'),
        ):
            self.assertIn(needle, _code(name), f"lost canonical case in {name}")

    def test_boundary_spellings_present(self) -> None:
        self.assertIn('"8000000000000000"', _code("DoubleAddLiteralRouteCheck.hs"))
        self.assertIn('"7fefffffffffffff"', _code("DoubleMulLiteralRouteCheck.hs"))
        self.assertIn('"8000000000000001"', _code("DoubleSubLiteralRouteCheck.hs"))
        self.assertIn('"80000000"', _code("FloatAddLiteralRouteCheck.hs"))
        self.assertIn('"00000000"', _code("FloatSubLiteralRouteCheck.hs"))


class NegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed inputs fail closed."""

    def test_mirror_bits_refuses_malformed(self) -> None:
        for text, width in (
            ("3ff000000000000", 16),
            ("3ff00000000000000", 16),
            ("", 16),
            ("3ff000000000000g", 16),
            ("3ff0 00000000000", 16),
            ("0x3ff0000000000000", 16),
            ("3f80000", 8),
            ("3f8000000", 8),
            ("", 8),
            ("3f80000g", 8),
            (" 3f800000", 8),
            ("3f800000 ", 8),
        ):
            with self.subTest(text=text):
                self.assertFalse(mirror_literal_bits(text, width), text)

    def test_refusal_cases_present_in_checks(self) -> None:
        for name, needle in (
            ("DoubleAddLiteralRouteCheck.hs", "malformed 15-digit bits refuse"),
            ("DoubleSubLiteralRouteCheck.hs", "malformed 15-digit bits refuse"),
            ("DoubleDivLiteralRouteCheck.hs", "phantom divideDouble#"),
            ("DoubleMulLiteralRouteCheck.hs", "phantom timesDouble#"),
            ("FloatSubLiteralRouteCheck.hs", "truly unknown primop remains outside"),
            ("FloatDivLiteralRouteCheck.hs", "minusFloat# mutant refuses"),
            ("FpAbsRouteCheck.hs", "wrong result representation refuses"),
            ("FpAbsRouteCheck.hs", "conflicting typed/raw inputs are ambiguous"),
            ("FpBitcastRouteCheck.hs", "wrong result representation refuses"),
            ("FpCompareCaseRouteCheck.hs", "unsupported operator remains outside"),
            ("FpCompareCaseRouteCheck.hs", "raw classifier does not admit"),
            ("CharChrRouteCheck.hs", "unsupported primitive refuses"),
        ):
            self.assertIn(needle, _code(name), f"lost refusal case in {name}")

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = Data.List.foldl' (+) 0 xs",
            "h = readHex s",
            "r = reads s",
            "m = Map.lookup k tbl",
            "v = lookup name fields",
            "g = uncons xs",
            "n = readMaybe s",
            "ok = not (null why)",
            "h = replicate 64 'a'",
            "r = isLeft res",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)
            self.assertEqual(_bare_foldl_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = indexList xs k"), [])


PROBE_SRC = r"""module Main (main) where

import DoubleAddLiteral (projectDoubleAddLiteralPlan)
import DoubleDivLiteral (projectDoubleDivLiteralPlan)
import DoubleMulLiteral (projectDoubleMulLiteralPlan)
import DoubleSubLiteral (projectDoubleSubLiteralPlan)
import FloatAddLiteral (projectFloatAddLiteralPlan)
import FloatDivLiteral (projectFloatDivLiteralPlan)
import FloatMulLiteral (projectFloatMulLiteralPlan)
import FloatSubLiteral (projectFloatSubLiteralPlan)
import FpAbs (projectFpAbsPlan)
import FpBitcast (projectFpBitcastPlan)
import FpCompareCase (projectFpCompareCasePlan)
import Data.List (isInfixOf)
import Jstg.Ast (AstDoc, readAstDoc)
import Jstg.Json
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc, routeWorker)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

hashA, hashB :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'

mkWorker :: String -> WantedWorker
mkWorker name = WantedWorker "main" "Main" name "v"

mkMethod :: String -> MethodSpec
mkMethod label = MethodSpec "hs/main/Main" label 0 1

gGlobal :: String -> JVal
gGlobal name = JObj [("entity", JStr "binding"), ("unit", JStr "main")
  , ("module", JStr "Main"), ("name", JStr name), ("ns", JStr "v")]

gLocal :: JVal
gLocal = JObj [("entity", JStr "binding"), ("name", JStr "x")
  , ("ns", JStr "v"), ("ord", JNum "0")]

litDoc :: String -> String -> String -> String -> Bool -> JVal
litDoc op rep name bits litFirst = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  , ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  , ("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  , ("producer", JNull), ("profile", JNull), ("requires", JArr [])
  , ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  , ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False)
      , ("binds", JArr [JObj [("binder", JObj [("id", gGlobal name)
          , ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
          , ("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant")
              , ("ccs", JStr "dont-care"), ("free", JArr [])
              , ("args", JArr [JObj [("id", gLocal), ("reps", JArr [JStr rep])]])
              , ("type_reps", JArr [JStr rep])
              , ("body", JObj [("e", JStr "op")
                  , ("op", JObj [("k", JStr "primop"), ("name", JStr op)])
                  , ("args", JArr (if litFirst
                      then [litVal, JObj [("var", gLocal)]]
                      else [JObj [("var", gLocal)], litVal]))
                  , ("result_reps", JArr [JStr rep])])])]])]])]
  where
    litVal = JObj [("lit", JObj [("l", JStr rep), ("bits", JStr bits)])]

absDoc :: String -> String -> String -> JVal
absDoc name input output = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  ,("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  ,("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  ,("producer", JNull), ("profile", JNull), ("requires", JArr [])
  ,("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  ,("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False)
    ,("binds", JArr [JObj
      [("binder", JObj [("id", gGlobal "worker")
        , ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
      ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant")
        ,("ccs", JStr "dont-care"), ("free", JArr [])
        ,("args", JArr [JObj [("id", gLocal), ("reps", JArr [JStr input])]])
        ,("type_reps", JArr [JStr output])
        ,("body", JObj [("e", JStr "op")
          ,("op", JObj [("k", JStr "primop"), ("name", JStr name)])
          ,("args", JArr [JObj [("var", gLocal)]])
          ,("result_reps", JArr [JStr output])])])]])]])]

chrLocal :: String -> JVal
chrLocal name = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum "0")]

chrDocFor :: String -> JVal
chrDocFor operation = JObj [("bindings", JArr [JObj
  [("binder", JObj [("exported", JBool True),
     ("id", JObj [("entity", JStr "binding"), ("module", JStr "Main"),
       ("name", JStr "rawChr"), ("ns", JStr "v"), ("unit", JStr "main")]),
     ("reps", JArr [JStr "lifted"])]),
   ("rhs", JObj [("args", JArr [JObj [("id", chrLocal "x")
     , ("reps", JArr [JStr "int"])] ]),
     ("body", JObj [("args", JArr [JObj [("var", chrLocal "x")]])
       , ("e", JStr "op")
       , ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr "word"])]),
     ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  ])]

cmpIdentity :: String -> String -> String -> Maybe String -> Maybe String -> JVal
cmpIdentity name ns entity unit modul = JObj
  ([ ("entity",JStr entity), ("name",JStr name), ("ns",JStr ns) ]
   ++ maybe [] (\v -> [("unit",JStr v)]) unit
   ++ maybe [] (\v -> [("module",JStr v)]) modul
   ++ if entity == "binding" && ns == "v" && unit == Nothing
        then [("ord",JNum (if name == "x" then "0" else if name == "y" then "1" else "2"))]
        else [])

cmpLocalX, cmpLocalY, cmpLocalCase :: JVal
cmpLocalX = cmpIdentity "x" "v" "binding" Nothing Nothing
cmpLocalY = cmpIdentity "y" "v" "binding" Nothing Nothing
cmpLocalCase = cmpIdentity "scrut" "v" "binding" Nothing Nothing

cmpTop :: String -> JVal
cmpTop name = cmpIdentity name "v" "binding" (Just "main") (Just "Main")

cmpArg :: String -> JVal -> JVal
cmpArg rep ident = JObj [("id",ident),("reps",JArr [JStr rep])]

cmpNumber :: String -> JVal
cmpNumber text = JObj [("l",JStr "number"),("type",JStr "int"),("value",JStr text)]

cmpAlt :: JVal -> JVal -> JVal
cmpAlt con rhs = JObj [("con",con),("binders",JArr []),("rhs",rhs)]

cmpDefaultCon, cmpTrueCon :: JVal
cmpDefaultCon = JObj [("c",JStr "default")]
cmpTrueCon = JObj [("c",JStr "lit"),("lit",cmpNumber "1")]

cmpCaseBody :: String -> JVal
cmpCaseBody op = JObj
  [("e",JStr "case")
  ,("scrut",JObj [("e",JStr "op")
    ,("op",JObj [("k",JStr "primop"),("name",JStr op)])
    ,("args",JArr [JObj [("var",cmpLocalX)],JObj [("var",cmpLocalY)]])
    ,("result_reps",JArr [JStr "int"])])
  ,("binder",JObj [("id",cmpLocalCase),("reps",JArr [JStr "int"])])
  ,("alt_type",JObj [("t",JStr "prim"),("rep",JStr "int")])
  ,("alts",JArr [cmpAlt cmpDefaultCon (JObj [("e",JStr "lit"),("lit",cmpNumber "29")])
    ,cmpAlt cmpTrueCon (JObj [("e",JStr "lit"),("lit",cmpNumber "17")])])]

cmpFixture :: String -> String -> String -> JVal
cmpFixture worker rep op = JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft")
  ,("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr [])
  ,("producer",JNull),("profile",JNull),("requires",JArr [])
  ,("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False)
    ,("binds",JArr [JObj
      [("binder",JObj [("id",cmpTop worker)
        ,("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",JObj [("kind",JStr "closure"),("update",JStr "reentrant")
        ,("ccs",JStr "dont-care"),("free",JArr [])
        ,("args",JArr [cmpArg rep cmpLocalX,cmpArg rep cmpLocalY])
        ,("type_reps",JArr [JStr "int"]),("body",cmpCaseBody op)])]])]])]

wantedF, wantedD, wantedEF :: WantedWorker
wantedF = WantedWorker "main" "Main" "rawFloatLtCase" "v"
wantedD = WantedWorker "main" "Main" "rawDoubleLtCase" "v"
wantedEF = WantedWorker "main" "Main" "rawFloatEqCase" "v"

methodF, methodD, methodEF :: MethodSpec
methodF = MethodSpec "hs/main/Main" "b71" 0 1
methodD = MethodSpec "hs/main/Main" "b72" 0 1
methodEF = MethodSpec "hs/main/Main" "b73" 0 1

withPlan :: Either String Plan -> (Plan -> Bool) -> Bool
withPlan (Right plan) predicate =
  validatePlan plan == Right () && predicate plan
withPlan (Left _) _ = False

withDoc :: JVal -> (AstDoc -> Bool) -> Bool
withDoc raw check = case readAstDoc raw of
  Right ast -> check ast
  Left _ -> False

isOutside :: LaneVerdict -> Bool
isOutside OutsideNativeIR = True
isOutside _ = False

isOutsideDoc :: WantedWorker -> MethodSpec -> JVal -> Bool
isOutsideDoc wanted method raw = case readAstDoc raw of
  Right ast -> isOutside (classifyWorkerDoc wanted method hashA hashB ast raw)
  Left _ -> False

refusedTo :: Either String Plan -> String -> Bool
refusedTo (Left why) fragment = fragment `isInfixOf` why
refusedTo (Right _) _ = False

hasOp :: Op -> Plan -> Bool
hasOp op plan = op `elem` pCode plan

gate110 :: Plan -> Bool
gate110 plan = pAdmission plan == Admission (pWorker plan) hashA hashB planGateV110

projectDbl :: String -> String -> JVal -> Either String Plan
projectDbl op name raw = case op of
  "+##" -> projectDoubleAddLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw
  "/##" -> projectDoubleDivLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw
  "*##" -> projectDoubleMulLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw
  _ -> projectDoubleSubLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw

projectFlt :: String -> String -> JVal -> Either String Plan
projectFlt op name raw = case op of
  "plusFloat#" -> projectFloatAddLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw
  "divideFloat#" -> projectFloatDivLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw
  "timesFloat#" -> projectFloatMulLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw
  _ -> projectFloatSubLiteralPlan (mkWorker name) (mkMethod "b7") hashA hashB raw

checks :: [(String, Bool)]
checks =
  [ ("r-dbl-add-exact", withPlan
      (projectDbl "+##" "rawAddOne"
        (litDoc "+##" "double" "rawAddOne" "3ff0000000000000" False))
      (\plan -> length (pCode plan) == 20
        && hasOp (OLdcLong 4607182418800017408) plan
        && hasOp ODAdd plan && gate110 plan))
  , ("r-dbl-div-exact", withPlan
      (projectDbl "/##" "rawDivByOneAndHalf"
        (litDoc "/##" "double" "rawDivByOneAndHalf" "3ff8000000000000" False))
      (\plan -> length (pCode plan) == 20
        && hasOp (OLdcLong 4609434218613702656) plan
        && hasOp ODDiv plan && gate110 plan))
  , ("r-dbl-mul-exact", withPlan
      (projectDbl "*##" "rawMulOneAndHalf"
        (litDoc "*##" "double" "rawMulOneAndHalf" "3ff8000000000000" False))
      (\plan -> length (pCode plan) == 20
        && hasOp (OLdcLong 4609434218613702656) plan
        && hasOp ODMul plan && gate110 plan))
  , ("r-dbl-sub-exact", withPlan
      (projectDbl "-##" "rawSubByOneAndHalf"
        (litDoc "-##" "double" "rawSubByOneAndHalf" "3ff8000000000000" False))
      (\plan -> length (pCode plan) == 26
        && hasOp (OLdcLong 4609434218613702656) plan
        && hasOp ODAdd plan && gate110 plan))
  , ("r-flt-add-exact", withPlan
      (projectFlt "plusFloat#" "rawAddOne"
        (litDoc "plusFloat#" "float" "rawAddOne" "3f800000" False))
      (\plan -> length (pCode plan) == 24
        && hasOp (OLdcInt 1065353216) plan
        && hasOp OFAdd plan && gate110 plan))
  , ("r-flt-div-exact", withPlan
      (projectFlt "divideFloat#" "rawDivByTwo"
        (litDoc "divideFloat#" "float" "rawDivByTwo" "40000000" False))
      (\plan -> length (pCode plan) == 24 && gate110 plan))
  , ("r-flt-mul-exact", withPlan
      (projectFlt "timesFloat#" "rawMulHalf"
        (litDoc "timesFloat#" "float" "rawMulHalf" "3fc00000" False))
      (\plan -> length (pCode plan) == 24 && gate110 plan))
  , ("r-flt-sub-exact", withPlan
      (projectFlt "minusFloat#" "rawSubByTwo"
        (litDoc "minusFloat#" "float" "rawSubByTwo" "40000000" False))
      (\plan -> length (pCode plan) == 24
        && hasOp OFAdd plan && gate110 plan))
  , ("r-abs-double-mask", withDoc
      (absDoc "fabsDouble#" "double" "double")
      (\ast -> withPlan
        (projectFpAbsPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        (\plan -> length (pCode plan) == 17
          && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && take 4 (drop 6 (pCode plan)) ==
            [OLLoad 2, OLdcLong 9223372036854775807, OLAnd, OLStore 4]
          && aGate (pAdmission plan) == planGateV11)))
  , ("r-bitcast-d2w64", withDoc
      (absDoc "castDoubleToWord64#" "double" "word64")
      (\ast -> withPlan
        (projectFpBitcastPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        (\plan -> length (pCode plan) == 15
          && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && aGate (pAdmission plan) == planGateV11)))
  , ("r-bitcast-f2w32", withDoc
      (absDoc "castFloatToWord32#" "float" "word32")
      (\ast -> withPlan
        (projectFpBitcastPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        (\plan -> length (pCode plan) == 17
          && aGate (pAdmission plan) == planGateV11)))
  , ("r-cmp-float-lt", withDoc
      (cmpFixture "rawFloatLtCase" "float" "ltFloat#")
      (\ast -> case classifyWorkerDoc wantedF methodF hashA hashB ast
        (cmpFixture "rawFloatLtCase" "float" "ltFloat#") of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectFpCompareCasePlan wantedF methodF hashA hashB ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawFloatLtCase" "v"
            && pMethod plan == MethodRef "hs/main/Main" "b71"
            && pAdmission plan == Admission (pWorker plan) hashA hashB planGateV16
            && length (pCode plan) == 33
            && OFCmpG `elem` pCode plan
            && OIflt "case_true" `elem` pCode plan
          OutsideNativeIR -> False
          AmbiguousLanes -> False
          LaneLowerRefused -> False))
  , ("r-cmp-double-lt", withDoc
      (cmpFixture "rawDoubleLtCase" "double" "<##")
      (\ast -> case classifyWorkerDoc wantedD methodD hashA hashB ast
        (cmpFixture "rawDoubleLtCase" "double" "<##") of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectFpCompareCasePlan wantedD methodD hashA hashB ast == Right plan
            && pAdmission plan == Admission (pWorker plan) hashA hashB planGateV16
            && length (pCode plan) == 31
            && ODCmpG `elem` pCode plan
            && OIflt "case_true" `elem` pCode plan
          OutsideNativeIR -> False
          AmbiguousLanes -> False
          LaneLowerRefused -> False))
  , ("r-chr-exact", withPlan
      (routeWorker (mkWorker "rawChr") (mkMethod "b7") hashA hashB (chrDocFor "chr#"))
      (\plan -> length (pCode plan) == 15
        && pWorker plan == WorkerIdent "main" "Main" "rawChr" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"))
  , ("p-dbl-add-negzero", withPlan
      (projectDbl "+##" "rawAddZero"
        (litDoc "+##" "double" "rawAddZero" "8000000000000000" False))
      (\plan -> hasOp (OLdcLong (-9223372036854775808)) plan && gate110 plan))
  , ("p-dbl-mul-maxfinite-left", withPlan
      (projectDbl "*##" "rawMulMax"
        (litDoc "*##" "double" "rawMulMax" "7fefffffffffffff" True))
      (\plan -> hasOp (OLdcLong 9218868437227405311) plan && gate110 plan))
  , ("p-flt-add-negzero", withPlan
      (projectFlt "plusFloat#" "rawAddZero"
        (litDoc "plusFloat#" "float" "rawAddZero" "80000000" False))
      (\plan -> hasOp (OLdcInt (-2147483648)) plan && gate110 plan))
  , ("p-flt-sub-negzero", withPlan
      (projectFlt "minusFloat#" "rawSubNegZero"
        (litDoc "minusFloat#" "float" "rawSubNegZero" "80000000" False))
      gate110)
  , ("p-abs-float", withDoc
      (absDoc "fabsFloat#" "float" "float")
      (\ast -> withPlan
        (projectFpAbsPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        (\plan -> length (pCode plan) == 17
          && take 4 (drop 6 (pCode plan)) ==
            [OLLoad 2, OLdcLong 2147483647, OLAnd, OLStore 4])))
  , ("p-bitcast-w32f", withDoc
      (absDoc "castWord32ToFloat#" "word32" "float")
      (\ast -> withPlan
        (projectFpBitcastPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        (\plan -> aGate (pAdmission plan) == planGateV11)))
  , ("p-cmp-float-eq", withDoc
      (cmpFixture "rawFloatEqCase" "float" "eqFloat#")
      (\ast -> case classifyWorkerDoc wantedEF methodEF hashA hashB ast
        (cmpFixture "rawFloatEqCase" "float" "eqFloat#") of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && length (pCode plan) == 33
            && OIfeq "case_true" `elem` pCode plan
            && pAdmission plan == Admission (pWorker plan) hashA hashB planGateV16
          OutsideNativeIR -> False
          AmbiguousLanes -> False
          LaneLowerRefused -> False))
  , ("n-dbl-15digit-refuses", refusedTo
      (projectDbl "+##" "rawAddOne"
        (litDoc "+##" "double" "rawAddOne" "3ff000000000000" False))
      "hexadecimal")
  , ("n-flt-7digit-refuses", refusedTo
      (projectFlt "plusFloat#" "rawAddOne"
        (litDoc "plusFloat#" "float" "rawAddOne" "3f80000" False))
      "hexadecimal")
  , ("n-dbldiv-phantom-refuses", refusedTo
      (projectDbl "/##" "rawDivByOneAndHalf"
        (litDoc "plusDouble#" "double" "rawDivByOneAndHalf" "3ff8000000000000" False))
      "must be direct /##")
  , ("n-fltadd-phantom-refuses", refusedTo
      (projectFlt "plusFloat#" "rawAddOne"
        (litDoc "minusFloat#" "float" "rawAddOne" "3f800000" False))
      "must be direct plusFloat#")
  , ("n-abs-wrongrep-refuses", withDoc
      (absDoc "fabsDouble#" "double" "word64")
      (\ast -> refusedTo
        (projectFpAbsPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        "unary FP closure"))
  , ("n-bitcast-wrongrep-refuses", withDoc
      (absDoc "castDoubleToWord64#" "double" "float")
      (\ast -> refusedTo
        (projectFpBitcastPlan (mkWorker "worker") (mkMethod "b7") hashA hashB ast)
        "identity differs"))
  , ("n-chr-ord-refuses", case routeWorker
      (mkWorker "rawChr") (mkMethod "b7") hashA hashB (chrDocFor "ord#") of
      Left why -> not (null why)
      Right _ -> False)
  , ("n-dbl-route-phantom-outside", isOutsideDoc
      (mkWorker "rawAddOne") (mkMethod "b7")
      (litDoc "plusDouble#" "double" "rawAddOne" "3ff0000000000000" False))
  , ("n-cmp-unsupported-outside", isOutsideDoc
      wantedF methodF
      (cmpFixture "rawFloatLtCase" "float" "unsupportedFloatCompare#"))
  , ("n-cmp-raw-legacy-outside", isOutside
      (classifyWorker wantedF methodF hashA hashB
        (cmpFixture "rawFloatLtCase" "float" "ltFloat#")))
  ]

runAll :: [(String, Bool)] -> IO Bool
runAll [] = pure True
runAll ((label, ok) : rest) = do
  putStrLn ("W231 " ++ label ++ " " ++ (if ok then "PASS" else "FAIL"))
  restOk <- runAll rest
  pure (ok && restOk)

main :: IO ()
main = do
  ok <- runAll checks
  if ok
    then putStrLn ("W231 SUMMARY " ++ show (length checks) ++ " cases passed")
    else hPutStrLn stderr "w231 probe failed" >> exitFailure
"""


class RuntimeProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    def test_probe_builds_strict_and_all_cases_pass(self) -> None:
        ghc = find_ghc914()
        self.assertIsNotNone(ghc, "no GHC 9.14 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w231-probe-") as work:
            proc = build_and_run_probe(ghc, work)
        self.assertEqual(
            proc.returncode, 0,
            f"probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
            f"STDERR:\n{proc.stderr[-2000:]}",
        )
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(f"W231 {name} PASS", proc.stdout,
                              f"probe case missing or failing: {name}\n"
                              + proc.stdout[-2000:])
        # Partition guards: no case may silently change legs.
        self.assertEqual([n for n in EXPECTED if n.startswith("r-")].__len__(), 14)
        self.assertEqual([n for n in EXPECTED if n.startswith("p-")].__len__(), 7)
        self.assertEqual([n for n in EXPECTED if n.startswith("n-")].__len__(), 10)
        self.assertNotIn(" FAIL", proc.stdout)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o/executables under native-hs/."""
        self.assertEqual(stray_products(), [])


if __name__ == "__main__":
    unittest.main()
