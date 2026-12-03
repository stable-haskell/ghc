# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(integer-wrapper-opt): word-bitops:wrapper,
integer-divmod, and primes warm outliers.

P0 lane diagnosis (measured on real benchmark JSTG, not speculation):

* ``word-bitops:wrapper`` routes four boxed ``Word#/Int#`` wrappers behind
  ``NOINLINE`` boundaries while ``word-bitops:direct`` inlines the raw
  primop cascade. The module-local passes already fire fully here (14
  small-wrapper inline sites and 12 forwarder call-through sites on the real
  ``Main.jstg.json``; zero wrapper calls remain post-pipeline): GHC resolves
  each wrapper to its typeclass instance method, and the forwarder
  collapses the local hop. The residual per-iteration cost is the four
  cross-module instance-method calls, which no module-local JSTG pass can
  see. The general gap fixed here is forwarder *chains*: a local forwarder
  to another local forwarder (the shape GHC worker/wrapper splits and
  layered ``NOINLINE`` wrappers produce) previously never collapsed because
  only external targets registered. ``ForwarderCallThroughPass`` now
  resolves every forwarder transitively to its external terminus once at
  registration (visited-set cycle guard; arity-mismatched links, cycles,
  and local non-forwarder termini fail closed).
* ``integer-divmod`` evaluates ``quotRem`` and ``divMod`` (plus single
  ``QUOT``/``REM``/``DIV``/``MOD``) over signed magnitudes up to 256 bits.
  ``IntegerFastOps`` already served the ``IS``/``IS`` leg; this lane adds
  three exact register-only legs ahead of the ``BigNat``/Knuth chain: one
  hardware division per ``IS``/``IS`` pair (``q = x / y; r = x - q * y``),
  unsigned single-word division when both magnitudes fit in one word
  (``IS`` as unsigned pattern, single-limb ``IP``/``IN``), and
  magnitude-shortcut answers for ``|a| < |b|`` and ``|a| == |b|``. GHC
  ``div``/``mod``/``quot``/``rem`` semantics hold exactly (truncation vs
  flooring, ``Long.MIN_VALUE``/negative-operand edges, zero-divisor
  decline, canonical ``Con.W1`` packs).
* ``primes`` is already primop-direct post-pipeline (the ``mod`` wrapper
  inlines, exposing ``remInt#``); its residual is loop dispatch downstream
  of these files. The passes above are pinned by their committed checks to
  keep firing there.

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the ``Note [Single-word and
  magnitude-shortcut division]`` lane, the ``resolveChain`` resolver, the
  ``RtsIntegerDivShortCheck``/``ForwarderChainCheck`` harnesses), asserted
  present post-fix and asserted absent at the pre-change parent resolved
  via ``git log --reverse --format=%P -S <marker>`` (``HEAD`` while the fix
  is uncommitted, never a bare ``HEAD:`` once committed).
* positive (+): the live Java differentials (exhaustive small grids,
  single-word limb-boundary edges, patterned multi-limb soup, ``MIN_VALUE``
  canonicality, chain collapse with byte-identical execution), the C2
  ``FreqInlineSize=325B`` bytecode audit on the hot entries, and the Python
  div/mod oracle laws on the edge corpus.
* negative (-): refusals fail closed (zero divisors, thunks, malformed
  tags, unknown operators, mutual/self cycles, local termini, arity
  mismatches, thunk aliases, shadowed uses), plus the INV-QUAL-006 scan
  (no benchmark-id gating, no new ``-Dghcjvm.*`` flags; the flag-sprawl
  audit reports no new/unknown flag from this lane, while its pre-existing
  registry drift owned by other tracks is reported, not hidden).

No timing assertions: this module pins the mechanism (identical answers,
intact refusals, bounded bytecode, general collapse), not wall-clock
ratios. This module never skips: an unavailable JDK or unbuilt classes
fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
FORWARDER_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ForwarderCallThroughPass.java"
SMALL_WRAPPER_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SmallWrapperInlinePass.java"
CONST_FOLD_PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsIntegerDivShortCheck.java"
CHAIN_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/ForwarderChainCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (INTEGER_FAST_OPS, FORWARDER_PASS)
NEW_CHECKS = (RTS_CHECK, CHAIN_CHECK)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("Single-word and magnitude-shortcut division", INTEGER_FAST_OPS),
    ("boxSignedMag", INTEGER_FAST_OPS),
    ("evalPairSingleWord", INTEGER_FAST_OPS),
    ("resolveChain", FORWARDER_PASS),
    ("transitively to its external terminus", FORWARDER_PASS),
    ("RtsIntegerDivShortCheck", RTS_CHECK),
    ("ForwarderChainCheck", CHAIN_CHECK),
)

# Positive legs the live harnesses must print (both JVM modes).
POSITIVE_MARKERS = (
    "divshort-single-division-pairs",
    "divshort-single-word-mixed",
    "divshort-canonical-packs",
    "divshort-magnitude-shortcuts",
    "divshort-perf-smoke-completes",
    "RtsIntegerDivShortCheck: all checks passed",
    "bigintopt-divmod-small-direct-differential",
    "RtsBigIntOpsOptCheck: all checks passed",
    "fwdchain: regression collapses every chain site",
    "fwdchain: pre/post agree",
    "forwarder-chain-cases ok",
    "forwarder-call-through-cases ok",
    "small-wrapper-inline-cases ok",
    "int-word-const-fold-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "divshort-divzero-declines",
    "divshort-refusals-fail-closed",
    "bigintopt-divzero-refuses",
    "bigintopt-refusals-fail-closed",
    "fwdchain: mutual cycle never rewrites",
    "fwdchain: self-loop never rewrites",
    "fwdchain: local terminus never rewrites",
    "fwdchain: thunk alias never rewrites",
    "fwdct: thunk alias never rewrites",
    "fwdct: local/capture/ccs never rewrite",
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay; only
# code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
)

# C2 frequently-inlined size budget (bytes) for the hot entries.
FREQ_INLINE_SIZE = 325
AUDITED_ENTRIES = ("evalBinaryOrNull", "evalPairToScratch")


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted)."""
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    first = proc.stdout.strip().splitlines()
    if not first or not first[0].strip():
        return "HEAD"
    return first[0].strip().split()[0]


def _show_at(rev: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        if "not in" in proc.stderr or "does not exist" in proc.stderr:
            return ""
        raise AssertionError(f"git show {rev}:{rel} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _javac_or_fail() -> str:
    javac = shutil.which("javac")
    if javac is None:
        raise AssertionError("javac not on PATH (JDK 25 required; no skips)")
    return javac


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("java not on PATH (JDK 25 required; no skips)")
    return java


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _code_length_map(class_file: Path) -> dict[str, int]:
    """Exact ``Code`` attribute ``code_length`` per method from class bytes."""
    d = class_file.read_bytes()
    assert d[:4] == b"\xca\xfe\xba\xbe", "not a class file"
    p = 8
    (n,) = struct.unpack(">H", d[p:p + 2])
    p += 2
    pool: list = [None]
    i = 1
    while i < n:
        tag = d[p]
        p += 1
        if tag == 1:
            (ln,) = struct.unpack(">H", d[p:p + 2])
            p += 2
            pool.append(("u", d[p:p + ln].decode("utf-8", "replace")))
            p += ln
        elif tag in (7, 8, 16, 19, 20):
            pool.append(("i", struct.unpack(">H", d[p:p + 2])[0]))
            p += 2
        elif tag == 15:
            pool.append(("x", None))
            p += 3
        elif tag in (9, 10, 11, 12, 17, 18, 3, 4):
            pool.append(("x", None))
            p += 4
        elif tag in (5, 6):
            pool.append(("x", None))
            p += 8
            pool.append(None)
            i += 1
        else:
            raise AssertionError(f"constant tag {tag} at index {i}")
        i += 1

    def utf(idx: int) -> str:
        return pool[idx][1]

    p += 6  # access, this, super
    (ic,) = struct.unpack(">H", d[p:p + 2])
    p += 2 + 2 * ic
    (fc,) = struct.unpack(">H", d[p:p + 2])
    p += 2
    for _ in range(fc):
        p += 6
        (ac,) = struct.unpack(">H", d[p:p + 2])
        p += 2
        for _ in range(ac):
            p += 2
            (ln,) = struct.unpack(">I", d[p:p + 4])
            p += 4 + ln
    (mc,) = struct.unpack(">H", d[p:p + 2])
    p += 2
    out: dict[str, int] = {}
    for _ in range(mc):
        p += 2
        name = utf(struct.unpack(">H", d[p:p + 2])[0])
        p += 4
        (ac,) = struct.unpack(">H", d[p:p + 2])
        p += 2
        for _ in range(ac):
            an = utf(struct.unpack(">H", d[p:p + 2])[0])
            p += 2
            (ln,) = struct.unpack(">I", d[p:p + 4])
            p += 4
            if an == "Code":
                p += 4
                (cl,) = struct.unpack(">I", d[p:p + 4])
                p += 4
                out[name] = cl
                p += ln - 8
            else:
                p += ln
    return out


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail on the pre-fix tree)."""

    def test_pins_present_post_fix(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                rev = _pre_change_parent(marker, path)
                old = _show_at(rev, path)
                self.assertNotIn(marker, old, f"{marker} already at {rev}")


def _trunc_divmod(n: int, d: int) -> tuple[int, int]:
    q = abs(n) // abs(d)
    if (n < 0) != (d < 0):
        q = -q
    return q, n - q * d


def _floor_divmod(n: int, d: int) -> tuple[int, int]:
    return n // d, n % d


class PositiveOracleLaws(unittest.TestCase):
    """Positive (+): div/mod arithmetic laws over the edge corpus."""

    EDGES = (
        0, 1, -1, 2, -2, 7, -7, 127, -128, 255, -256,
        2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
        2**64 - 1, -(2**64 - 1),
        (1 << 200) + 3, -((1 << 130) + 1), 1 << 300,
    )

    def test_quotrem_laws(self) -> None:
        for n in self.EDGES:
            for d in self.EDGES:
                if d == 0:
                    continue
                q, r = _trunc_divmod(n, d)
                self.assertEqual(q * d + r, n, f"reconstruct {n} {d}")
                self.assertTrue(r == 0 or abs(r) < abs(d), f"bound {n} {d}")
                self.assertTrue(r == 0 or (r > 0) == (n > 0), f"sign {n} {d}")

    def test_divmod_laws(self) -> None:
        for n in self.EDGES:
            for d in self.EDGES:
                if d == 0:
                    continue
                m_q, m = _floor_divmod(n, d)
                self.assertEqual(m_q * d + m, n, f"reconstruct {n} {d}")
                self.assertTrue(m == 0 or abs(m) < abs(d), f"bound {n} {d}")
                self.assertTrue(m == 0 or (m > 0) == (d > 0), f"sign {n} {d}")

    def test_floor_derives_from_trunc(self) -> None:
        for n in self.EDGES:
            for d in self.EDGES:
                if d == 0:
                    continue
                q, r = _trunc_divmod(n, d)
                expect = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), expect, f"alias {n} {d}")
                else:
                    self.assertEqual((q - 1, r + d), expect, f"adjust {n} {d}")

    def test_minbound_edges(self) -> None:
        n, d = -(2**63), -1
        self.assertEqual(_trunc_divmod(n, d), (2**63, 0))
        self.assertEqual(_floor_divmod(n, d), (2**63, 0))
        self.assertEqual(_trunc_divmod(-(2**63) - 1, 1), (-(2**63) - 1, 0))
        self.assertEqual(_floor_divmod(2**64 - 1, -(2**63)), (-2, -1))


class NoBenchmarkSpecialCasing(unittest.TestCase):
    """INV-QUAL-006: no workload-gated logic in the touched lane files."""

    def test_no_forbidden_tokens_in_code(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                code = _code_without_comments(path.read_text(encoding="utf-8")).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(token.lower(), code,
                                     "%s mentions %r outside comments" % (path.name, token))

    def test_no_new_system_properties_or_flags(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertNotIn("System.getProperty", text)
                self.assertNotIn("System.getenv", text)
                self.assertNotIn("-Dghcjvm", text)

    def test_flag_sprawl_no_new_flags_from_this_lane(self) -> None:
        # The registry audit is red on the base tree for pre-existing
        # staleness/drift owned by other tracks (stale compiler flags, env
        # vars, ref-count drift on longstanding flags); regenerating it is
        # out of scope for this lane. What this lane must guarantee is
        # zero NEW flags: the audit must report no unknown/new flag and no
        # problem line touching this lane's files.
        proc = subprocess.run(
            ["python3", str(FLAG_AUDIT), "--check"],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        report = proc.stdout + proc.stderr
        print(f"flag-sprawl audit exit={proc.returncode} "
              f"(pre-existing problems elsewhere are out of scope)")
        problems = [ln.strip()[2:].strip() for ln in report.splitlines()
                    if ln.strip().startswith("- ")]
        print(f"flag-sprawl problem lines: {len(problems)}")
        for line in problems:
            low = line.lower()
            # The only failure mode this lane can introduce is an
            # unregistered (new) flag; stale/drift lines on longstanding
            # flags belong to other tracks.
            self.assertFalse(low.startswith("unregistered flag"),
                             f"new flag from this lane: {line}")
            for token in ("divshort", "fwdchain", "wrapper-opt",
                          "integerfastops", "forwardercallthrough"):
                self.assertNotIn(token, low,
                                 f"audit problem touches this lane: {line}")


def _build_rts_classes(parent: Path) -> Path:
    """Hermetic strict build of the RTS plus the RTS checks (no build tree)."""
    classes = parent / "classes"
    classes.mkdir()
    for check in (ROOT / "jvm/rts/test/ghcjvm/rts/RtsIntegerDivShortCheck.java",
                  ROOT / "jvm/rts/test/ghcjvm/rts/RtsBigIntOpsOptCheck.java"):
        build = subprocess.run(
            [_javac_or_fail(), "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(classes), "--source-path", str(ROOT / "jvm/rts/src"),
             str(check)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280,
        )
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


class BytecodeAudit(unittest.TestCase):
    """C2 FreqInlineSize audit: the hot entries stay under 325B of bytecode."""

    @classmethod
    def setUpClass(cls) -> None:
        _javac_or_fail()
        tmp = tempfile.TemporaryDirectory(prefix="divshort-audit-")
        cls._tmp = tmp
        cls.classes = _build_rts_classes(Path(tmp.name))
        cls.lengths = _code_length_map(
            cls.classes / "ghcjvm/rts/IntegerFastOps.class")

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_hot_entries_fit_inline_budget(self) -> None:
        for entry in AUDITED_ENTRIES:
            with self.subTest(entry=entry):
                self.assertIn(entry, self.lengths, f"no Code for {entry}")
                self.assertLess(self.lengths[entry], FREQ_INLINE_SIZE,
                                f"{entry} is {self.lengths[entry]}B, "
                                f"over the C2 FreqInlineSize={FREQ_INLINE_SIZE}B budget")

    def test_lane_lengths_reported(self) -> None:
        for name in ("evalBinarySmall", "evalBinaryWide", "evalPairWide",
                     "evalDivShort", "evalPairShort", "evalDivSingleWord",
                     "evalPairSingleWord", "evalDivMagShort", "boxSignedMag"):
            with self.subTest(name=name):
                self.assertIn(name, self.lengths, f"no Code for {name}")
                print(f"lane {name}: {self.lengths[name]}B")


def _run_java(classpath: str, main: str, xint: bool) -> subprocess.CompletedProcess:
    cmd = [_java_or_fail(), "-Xmx384m", "-Xverify:all"]
    if xint:
        cmd += ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]
    cmd += ["-cp", classpath, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


class JavaRtsTriad(unittest.TestCase):
    """Live RTS checks in both JVM modes."""

    @classmethod
    def setUpClass(cls) -> None:
        _java_or_fail()
        tmp = tempfile.TemporaryDirectory(prefix="divshort-rts-")
        cls._tmp = tmp
        cls.classes = _build_rts_classes(Path(tmp.name))
        cls.outputs: dict[tuple[str, bool], subprocess.CompletedProcess] = {}
        for main in ("ghcjvm.rts.RtsIntegerDivShortCheck",
                     "ghcjvm.rts.RtsBigIntOpsOptCheck"):
            for xint in (False, True):
                proc = _run_java(str(cls.classes), main, xint)
                cls.outputs[(main, xint)] = proc

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_positive_markers_both_modes(self) -> None:
        tails = {
            "ghcjvm.rts.RtsIntegerDivShortCheck":
                "RtsIntegerDivShortCheck: all checks passed",
            "ghcjvm.rts.RtsBigIntOpsOptCheck":
                "RtsBigIntOpsOptCheck: all checks passed",
        }
        for (main, xint), proc in self.outputs.items():
            with self.subTest(main=main, xint=xint):
                self.assertEqual(proc.returncode, 0,
                                 f"{main} xint={xint} failed:\n"
                                 + proc.stderr[-4000:] + proc.stdout[-4000:])
                needle = "divshort-" if "DivShort" in main else "bigintopt-"
                for marker in [m for m in POSITIVE_MARKERS
                               if m.startswith(needle) or m == tails[main]]:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")

    def test_negative_markers_both_modes(self) -> None:
        for (main, xint), proc in self.outputs.items():
            with self.subTest(main=main, xint=xint):
                needle = "divshort-" if "DivShort" in main else "bigintopt-"
                markers = [m for m in NEGATIVE_MARKERS if m.startswith(needle)]
                self.assertTrue(markers, f"no negative markers for {main}")
                for marker in markers:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")


def _built_classes() -> dict[str, Path]:
    """Built module classes; fail loudly when the batch build did not run."""
    out = {}
    for module in ("rts", "compiler", "compiler-test"):
        probe = {"rts": "ghcjvm/rts/Con.class",
                 "compiler": "ghcjvm/compiler/Jstg.class",
                 "compiler-test": "ghcjvm/compiler/ForwarderChainCheck.class"}[module]
        p = ROOT / ".build" / "jvm" / module / probe
        if not p.is_file():
            raise AssertionError(
                f"built {module} classes absent ({probe}); "
                "run rts/compiler/compiler-test-build-fast first (no skips)")
        out[module] = ROOT / ".build" / "jvm" / module
    return out


class JavaCompilerTriad(unittest.TestCase):
    """Live compiler checks in both JVM modes (built tree classes)."""

    @classmethod
    def setUpClass(cls) -> None:
        _java_or_fail()
        mods = _built_classes()
        cls.cp = ":".join(str(mods[m]) for m in ("rts", "compiler", "compiler-test"))
        cls.outputs: dict[tuple[str, bool], subprocess.CompletedProcess] = {}
        for main in ("ghcjvm.compiler.ForwarderChainCheck",
                     "ghcjvm.compiler.ForwarderCallThroughCheck",
                     "ghcjvm.compiler.SmallWrapperInlineCheck",
                     "ghcjvm.compiler.IntWordConstFoldCheck"):
            for xint in (False, True):
                proc = _run_java(cls.cp, main, xint)
                cls.outputs[(main, xint)] = proc

    def test_positive_markers_both_modes(self) -> None:
        tails = {
            "ghcjvm.compiler.ForwarderChainCheck": "forwarder-chain-cases ok",
            "ghcjvm.compiler.ForwarderCallThroughCheck": "forwarder-call-through-cases ok",
            "ghcjvm.compiler.SmallWrapperInlineCheck": "small-wrapper-inline-cases ok",
            "ghcjvm.compiler.IntWordConstFoldCheck": "int-word-const-fold-cases ok",
        }
        needles = {
            "ghcjvm.compiler.ForwarderChainCheck": "fwdchain:",
            "ghcjvm.compiler.ForwarderCallThroughCheck": "fwdct:",
            "ghcjvm.compiler.SmallWrapperInlineCheck": "swi:",
            "ghcjvm.compiler.IntWordConstFoldCheck": "iwc:",
        }
        for (main, xint), proc in self.outputs.items():
            with self.subTest(main=main, xint=xint):
                self.assertEqual(proc.returncode, 0,
                                 f"{main} xint={xint} failed:\n"
                                 + proc.stderr[-4000:] + proc.stdout[-4000:])
                self.assertIn(tails[main], proc.stdout, "missing tail marker")
                self.assertNotIn("FAIL ", proc.stdout, "check refusal failure")
                for marker in [m for m in POSITIVE_MARKERS
                               if m.startswith(needles[main])]:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")

    def test_negative_markers_both_modes(self) -> None:
        needles = {
            "ghcjvm.compiler.ForwarderChainCheck": "fwdchain:",
            "ghcjvm.compiler.ForwarderCallThroughCheck": "fwdct:",
            "ghcjvm.compiler.SmallWrapperInlineCheck": "swi:",
            "ghcjvm.compiler.IntWordConstFoldCheck": "iwc:",
        }
        for (main, xint), proc in self.outputs.items():
            with self.subTest(main=main, xint=xint):
                for marker in [m for m in NEGATIVE_MARKERS
                               if m.startswith(needles[main])]:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")


if __name__ == "__main__":
    unittest.main()
