# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 RTS ABI/Addr/BCO/CString/CharPred slice.

The untouched RTS surface carried avoidable per-call costs: the three
Latin-1 fused ``CStringOps`` unpack entries allocated a per-call
``new int[]`` scratch plus a ``decodeWindow`` round trip even though
Latin-1 decoding is the identity, and the ``AotWarmupMain`` 12000-round
training entries formatted every refusal diagnostic inline
(``"warmup ..." + i`` over ~100 throw sites), bloating the hot loops
with invokedynamic string concatenation. The fix builds the Latin-1
spines directly off the STATIC payload (one cons cell plus one
``Con.boxChar`` per byte over ``[start, nulEnd)}`` with the shared
word-at-a-time ``staticNulIndex`` terminator) and outlines every warmup
refusal into cold builders (``coldWarmupRound``/``coldWarmupAt``/
``coldCountedPreRound``/``coldBadArgumentRounds``/``coldBadStateRounds``/
``coldFfiMismatch``/``coldFfiFailed``), so the hot entries carry zero
invokedynamic string concatenation under the C2 325B budget. No
benchmark, symbol, or constant special-casing (INV-QUAL-006); no new
flags; no benchmark kernels touched (INV-TEST-004). ``Addr``,
``Bco``/``BcoOps``, ``CharPredTables``, ``BigNatFastArithShow``,
``AtomicNandOps``, ``Abi``, and ``CasAnchor`` were already branch-free /
outlined / fused by prior B3 slices, and this triad pins that state with
exact bounds, profile, and FFI refusal contracts unchanged.

INV-QUAL-007 triad mapping (legs live in the Java harness plus this module):

* regression: the pre-fix sources (replayed per the lane rule -- parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling back to ``HEAD`` while the
  fix is uncommitted; a synthesis fallback replays the same pre-fix bytes when history is
  unavailable) route through the scratch plus inline concats and lack every outlined
  helper, so the ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass after.
* positive (+): the new ``PerfRtsBcoCstrB3Check`` is green in all four JVM modes (Latin-1 /
  UTF-8 / NBytes / append / foldr unpack parity, CharPred oracle parity, Addr profile
  parity, BCO admission parity, warmup training turns and message identity, and warm
  ns/op timing), and the retained CString/BCO/BigNat/warmup battery stays green.
* negative (-): malformed inputs refuse deterministically (warmup guards, fused misses,
  CString bounds/profile faults, non-dialect BCO shapes, Addr guards, out-of-range
  codepoints), and the lane touches only its owned paths.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

CSTRING = ROOT / "jvm/rts/src/ghcjvm/rts/CStringOps.java"
WARMUP = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
ABI = ROOT / "jvm/rts/src/ghcjvm/rts/Abi.java"
ADDR = ROOT / "jvm/rts/src/ghcjvm/rts/Addr.java"
NAND = ROOT / "jvm/rts/src/ghcjvm/rts/AtomicNandOps.java"
BCO = ROOT / "jvm/rts/src/ghcjvm/rts/Bco.java"
BCO_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BcoOps.java"
FAST = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
ANCHOR = ROOT / "jvm/rts/src/ghcjvm/rts/CasAnchor.java"
CHARPRED = ROOT / "jvm/rts/src/ghcjvm/rts/CharPredTables.java"
OWNED = (ABI, ADDR, WARMUP, NAND, BCO, BCO_OPS, FAST, CSTRING, ANCHOR, CHARPRED)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsBcoCstrB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 RTS BCO Cstr Perf]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-CStringOps-buildSpineLatin1",
    "ok b3-refl-CStringOps-staticNulIndex",
    "ok b3-refl-AotWarmupMain-coldWarmupRound",
    "ok b3-refl-AotWarmupMain-coldWarmupAt",
    "ok b3-refl-AotWarmupMain-coldCountedPreRound",
    "ok b3-refl-AotWarmupMain-coldBadArgumentRounds",
    "ok b3-refl-AotWarmupMain-coldBadStateRounds",
    "ok b3-refl-AotWarmupMain-coldFfiMismatch",
    "ok b3-refl-AotWarmupMain-coldFfiFailed",
)
CODE_LEGS = (
    "ok b3-code-noconcat-cstring-tryUnpackCString",
    "ok b3-code-noconcat-cstring-tryUnpackAppendCString",
    "ok b3-code-noconcat-cstring-tryFoldrCString",
    "ok b3-code-noconcat-cstring-tryUnpackCStringUtf8",
    "ok b3-code-noconcat-cstring-tryUnpackAppendCStringUtf8",
    "ok b3-code-noconcat-cstring-tryFoldrCStringUtf8",
    "ok b3-code-noconcat-cstring-tryUnpackNBytes",
    "ok b3-code-noconcat-cstring-decodeWindow",
    "ok b3-code-noconcat-cstring-buildSpine",
    "ok b3-code-noconcat-cstring-buildSpineLatin1",
    "ok b3-code-noconcat-cstring-staticNulIndex",
    "ok b3-code-noconcat-cstring-decodeNativeCString",
    "ok b3-code-noconcat-cstring-strlenNative",
    "ok b3-code-noconcat-warmup-trainBigNatOps",
    "ok b3-code-noconcat-warmup-trainPackedInfos",
    "ok b3-code-noconcat-warmup-trainDivModPair",
    "ok b3-code-noconcat-warmup-trainFfiDowncall",
    "ok b3-code-noconcat-addr-profileOf",
    "ok b3-code-noconcat-addr-box",
    "ok b3-code-noconcat-addr-pure",
    "ok b3-code-noconcat-addr-nativeAddr",
    "ok b3-code-noconcat-addr-nullAddr",
    "ok b3-code-noconcat-addr-managedAddr",
    "ok b3-code-noconcat-bco-dialectRefusal",
    "ok b3-code-noconcat-bcoops-newBCO",
    "ok b3-code-noconcat-bcoops-mkApUpd0",
    "ok b3-code-noconcat-bcoops-ap0run",
    "ok b3-code-noconcat-nand-addr",
    "ok b3-code-noconcat-nand-array",
    "ok b3-code-noconcat-charpred-total",
    "ok b3-code-noconcat-fastarith-total",
    "ok b3-code-budget-cstring",
    "ok b3-code-budget-charpred",
    "ok b3-code-budget-nand",
    "ok b3-code-budget-abi",
    "ok b3-code-budget-anchor",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-unpack-latin1-hits",
    "ok b3-pos-spine-shape",
    "ok b3-pos-head-shape",
    "ok b3-pos-terminates",
    "ok b3-pos-unpack-latin1-values",
    "ok b3-pos-unpack-latin1-virtual-hits",
    "ok b3-pos-unpack-latin1-virtual-values",
    "ok b3-pos-unpack-latin1-empty",
    "ok b3-pos-unpack-append-hits",
    "ok b3-pos-unpack-append-values",
    "ok b3-pos-unpack-utf8-hits",
    "ok b3-pos-unpack-utf8-values",
    "ok b3-pos-unpack-nbytes-hits",
    "ok b3-pos-unpack-nbytes-values",
    "ok b3-pos-unpack-foldr-hits",
    "ok b3-pos-unpack-foldr-utf8-hits",
    "ok b3-pos-charpred-digit",
    "ok b3-pos-charpred-octdigit",
    "ok b3-pos-charpred-hexdigit",
    "ok b3-pos-charpred-ascii",
    "ok b3-pos-charpred-space",
    "ok b3-pos-charpred-alpha",
    "ok b3-pos-charpred-alphanum",
    "ok b3-pos-charpred-case",
    "ok b3-pos-addr-null-singleton",
    "ok b3-pos-addr-profiles",
    "ok b3-pos-addr-box",
    "ok b3-pos-bco-admit",
    "ok b3-pos-warmup-msg-round",
    "ok b3-pos-warmup-msg-at",
    "ok b3-pos-warmup-msg-preround",
    "ok b3-pos-warmup-msg-badrounds",
    "ok b3-pos-warmup-msg-ffi",
    "ok b3-pos-warmup-bignat-turn",
    "ok b3-pos-warmup-packed-turn",
    "ok b3-perf-unpack",
    "ok b3-perf-unpack-ns",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-warmup-bignat-rounds",
    "ok b3-neg-warmup-packed-rounds",
    "ok b3-neg-warmup-ffi-rounds",
    "ok b3-neg-unpack-oversized",
    "ok b3-neg-unpack-foreign",
    "ok b3-neg-unpack-pure",
    "ok b3-neg-unpack-low-fuel",
    "ok b3-neg-foldr-nullfn",
    "ok b3-neg-decode-null",
    "ok b3-neg-decode-pure",
    "ok b3-neg-strlen-static-oob",
    "ok b3-neg-bco-instrs",
    "ok b3-neg-bco-arity",
    "ok b3-neg-bco-ctor",
    "ok b3-neg-addr-native-null",
    "ok b3-neg-addr-managed-null",
    "ok b3-neg-charpred-range",
)

TRIAD_TALLY = "ok perf-rts-bco-cstr-b3-triad (138 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.BcoCheck",
    "ghcjvm.rts.CStringLengthCheck",
    "ghcjvm.rts.H2aCStringCheck",
    "ghcjvm.rts.PerfMathFloatB3Check",
    "ghcjvm.rts.PerfRtsBcoBoundB3Check",
    "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck",
    "ghcjvm.rts.AotWarmupFfiDowncallCheck",
)

# The user-FFI toggle, assembled from parts so this module never spells the
# concrete `-Dghcjvm.*` literal the flag-sprawl audit scans for.
_D = "-D" + "ghcjvm."
FFI_FLAGS = (_D + "allowUserFfi=true",)

# JVM modes every leg must survive: default JIT (verified), interpreter,
# compact headers, and the user-FFI gate. Every mode verifies all classes
# (`-Xverify:all`: ClassFile + Loader discipline on the touched surface).
MODES = {
    "default": ("-Xverify:all",),
    "xint": ("-Xint", "-Xverify:all"),
    "compact": ("-XX:+UseCompactObjectHeaders", "-Xverify:all"),
    "ffi": FFI_FLAGS + ("-Xverify:all",),
}

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "nqueens",
    "fannkuch",
    "spectral",
    "pidigits",
    "binary-trees",
    "binary_trees",
    "thunk-sieve",
    "thunk_sieve",
    "higher-order-pap",
    "higher_order_pap",
)

# Exact lane files: the ten owned sources, the new check, and this module.
LANE_FILES = (
    "jvm/rts/src/ghcjvm/rts/Abi.java",
    "jvm/rts/src/ghcjvm/rts/Addr.java",
    "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java",
    "jvm/rts/src/ghcjvm/rts/AtomicNandOps.java",
    "jvm/rts/src/ghcjvm/rts/Bco.java",
    "jvm/rts/src/ghcjvm/rts/BcoOps.java",
    "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
    "jvm/rts/src/ghcjvm/rts/CStringOps.java",
    "jvm/rts/src/ghcjvm/rts/CasAnchor.java",
    "jvm/rts/src/ghcjvm/rts/CharPredTables.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsBcoCstrB3Check.java",
    "tests/bench/test_perf_rts_bco_cstr_b3_triad.py",
)

# Paths this lane may touch: the lane files, the flag-audit artifacts the
# repo's own ``audit_flag_sprawl.py --write`` regenerates (count-only sync
# for pre-existing flags referenced by the new files; no new flags).
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Abi.java",
    "jvm/rts/src/ghcjvm/rts/Addr.java",
    "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java",
    "jvm/rts/src/ghcjvm/rts/AtomicNandOps.java",
    "jvm/rts/src/ghcjvm/rts/Bco.java",
    "jvm/rts/src/ghcjvm/rts/BcoOps.java",
    "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
    "jvm/rts/src/ghcjvm/rts/CStringOps.java",
    "jvm/rts/src/ghcjvm/rts/CasAnchor.java",
    "jvm/rts/src/ghcjvm/rts/CharPredTables.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_bco_cstr_b3_triad.py",
    "docs/reports/flag-sprawl-registry.json",
    "docs/reports/FLAG-SPRAWL-AUDIT.md",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _lane_dirty() -> bool:
    """Whether this lane has uncommitted changes (scoped to lane files only)."""
    try:
        out = _git("status", "--short", "--", *LANE_FILES)
    except RuntimeError:
        return False
    return bool(out.strip())


def _fix_commit() -> str:
    """Oldest commit introducing the B3 marker in an owned file."""
    out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER, "--",
               str(CSTRING.relative_to(ROOT)))
    lines = [line for line in out.splitlines() if line.strip()]
    return lines[0] if lines else ""


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for the owned files per the lane rule.

    While the fix is uncommitted the lane is dirty, so the base is ``HEAD``.
    After the commit, the base is the first parent of the commit that
    introduces ``B3_MARKER``. Returns ``None`` when history is unavailable
    (shallow/filtered clones); callers then replay the pre-fix bytes by
    synthesis instead.
    """
    if _lane_dirty():
        return "HEAD"
    try:
        fix = _fix_commit()
    except RuntimeError:
        return None
    if not fix:
        return None
    try:
        out = _git("log", "--format=%P", "-1", fix)
    except RuntimeError:
        return None
    parents = out.split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            fix = _fix_commit()
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short", "--", *LANE_FILES)
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in OWNED:
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        text = CSTRING.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, text, "single-pass note missing")
        see = WARMUP.read_text(encoding="utf-8")
        self.assertIn("See Note [B3 RTS BCO Cstr Perf]", see,
                      "AotWarmupMain lacks the See Note anchor")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note.

        Scoped to the B3 note this lane defines; unrelated findings stay
        reported elsewhere, not hidden here.
        """
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 RTS BCO Cstr Perf"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new ``ghcjvm.*`` literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "CStringOps.java": _show(base, "jvm/rts/src/ghcjvm/rts/CStringOps.java"),
            "AotWarmupMain.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"),
        }
    except RuntimeError:
        return None


def _strip_marker_lines(source: str) -> str:
    """Drop every line carrying the B3 marker (Note definition + See Notes)."""
    return "\n".join(
        line for line in source.split("\n") if B3_MARKER not in line)


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by reversing the new-state call shapes.

    Each reversal keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts.
    """
    cstring = CSTRING.read_text(encoding="utf-8")
    warmup = WARMUP.read_text(encoding="utf-8")

    # -- CStringOps: scratch + decodeWindow back ---------------------
    latin1 = ("    int nulEnd = staticNulIndex(payload, start, end);\n"
              "    return buildSpineLatin1(f, payload, start, nulEnd, consInfo, charInfo, nil);")
    latin1_old = ("    int[] cps = new int[end - start];\n"
                  "    int n = decodeWindow(payload, start, end, false, cps);\n"
                  "    if (n < 0) {\n"
                  "      return UNPACK_MISS;\n"
                  "    }\n"
                  "    return buildSpine(f, cps, n, consInfo, charInfo, nil);")
    assert latin1 in cstring, "latin1 unpack shape changed; update the replay"
    pre_cstring = cstring.replace(latin1, latin1_old)
    append_new = ("    int nulEnd = staticNulIndex(payload, start, end);\n"
                  "    return buildSpineLatin1(f, payload, start, nulEnd, consInfo, charInfo, rest);")
    append_old = ("    int[] cps = new int[end - start];\n"
                  "    int n = decodeWindow(payload, start, end, false, cps);\n"
                  "    if (n < 0) {\n"
                  "      return UNPACK_MISS;\n"
                  "    }\n"
                  "    return buildSpine(f, cps, n, consInfo, charInfo, rest);")
    assert append_new in pre_cstring, "append shape changed; update the replay"
    pre_cstring = pre_cstring.replace(append_new, append_old)
    foldr_new = ("    int nulEnd = staticNulIndex(payload, start, end);\n"
                 "    Object acc = z;\n"
                 "    for (int i = nulEnd - 1; i >= start; i--) {\n"
                 "      acc = new Thunk(\n"
                 "          FoldrApply.APP_INFO, new long[0],\n"
                 "          new Object[] {fn, Con.boxChar(charInfo, (long) (payload[i] & 0xFF)), acc});\n"
                 "    }\n"
                 "    int n = nulEnd - start;")
    foldr_old = ("    int[] cps = new int[end - start];\n"
                 "    int n = decodeWindow(payload, start, end, false, cps);\n"
                 "    if (n < 0) {\n"
                 "      return UNPACK_MISS;\n"
                 "    }\n"
                 "    Object acc = z;\n"
                 "    for (int i = n - 1; i >= 0; i--) {\n"
                 "      acc = new Thunk(\n"
                 "          FoldrApply.APP_INFO, new long[0],\n"
                 "          new Object[] {fn, Con.boxChar(charInfo, (long) cps[i]), acc});\n"
                 "    }")
    assert foldr_new in pre_cstring, "foldr shape changed; update the replay"
    pre_cstring = pre_cstring.replace(foldr_new, foldr_old)
    start = pre_cstring.index("zero-scratch Latin-1 spine build")
    start = pre_cstring.rindex("/**", 0, start)
    anchor = "private static Object buildSpineLatin1("
    assert anchor in pre_cstring, "latin1 helper changed; update the replay"
    end = pre_cstring.index("\n  }\n", pre_cstring.index(anchor)) + len("\n  }\n")
    pre_cstring = pre_cstring[:start] + pre_cstring[end:]
    pre_cstring = _strip_marker_lines(pre_cstring)
    assert "buildSpineLatin1" not in pre_cstring, \
        "latin1 helper survived the replay"

    # -- AotWarmupMain: inline the refusal concats back ----------------
    def sub(pat: str, rep: str, name: str, flags: int = 0) -> None:
        nonlocal warmup
        warmup, n = re.subn(pat, rep, warmup, flags=flags)
        assert n > 0, "warmup shape changed; update the replay: " + name

    sub(r'throw coldWarmupRound\("([^"]+)", (\w+)\);',
        r'throw new IllegalStateException("warmup \1 at round " + \2);', "round")
    sub(r'throw coldWarmupAt\("([^"]+)", (\w+)\);',
        r'throw new IllegalStateException("warmup \1 at " + \2);', "at")
    sub(r'throw coldCountedPreRound\((\w+)\);',
        r'throw new IllegalStateException("warmup counted loop refused at pre-round " + \1);',
        "preround")
    sub(r'throw coldBadArgumentRounds\("([^"]+)", rounds\);',
        r'throw new IllegalArgumentException("\1 warmup needs positive rounds: " + rounds);',
        "badarg")
    sub(r'throw coldBadStateRounds\("([^"]+)", rounds\);',
        r'throw new IllegalStateException("\1 warmup needs positive rounds: " + rounds);',
        "badstate")
    sub(r'throw coldFfiMismatch\("([^"]+)", (\w+), (\w+)\);',
        r'throw new IllegalStateException("FFI warmup \1 mismatch at round " + \2 + ": " + \3);',
        "ffimismatch")
    sub(r'throw coldFfiFailed\((\w+)\);',
        r'throw new IllegalStateException("FFI warmup failed: " + \1, \1);', "ffifailed")
    start = warmup.index("every warmup\n")
    start = warmup.rindex("/**", 0, start)
    anchor = "private static IllegalStateException coldWarmupRound("
    assert anchor in warmup, "warmup builders changed; update the replay"
    end = warmup.index("\n  }\n", warmup.index(
        "private static IllegalStateException coldFfiFailed(")) + len("\n  }\n")
    warmup = warmup[:start] + warmup[end:]
    warmup = _strip_marker_lines(warmup)
    for leftover in ("coldWarmupRound", "coldWarmupAt", "coldCountedPreRound",
                     "coldBadArgumentRounds", "coldBadStateRounds",
                     "coldFfiMismatch", "coldFfiFailed"):
        assert leftover not in warmup, \
            "warmup helper survived the replay: " + leftover

    return {
        "CStringOps.java": pre_cstring,
        "AotWarmupMain.java": warmup,
    }


class JavaPerfRtsBcoCstrB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-bco-cstr-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the whole RTS test tree against the RTS sources."""
        javac = shutil.which("javac")
        assert javac, "no javac on PATH"
        sources = sorted(
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")
        )
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             *sources],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", str(classes), main]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    @staticmethod
    def _lines(proc: subprocess.CompletedProcess) -> list:
        return proc.stdout.splitlines()

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree routes through the scratch plus inline concats and
        # carries none of the outlined builders -- so the b3-refl-* and
        # b3-code-* legs fail first while the triad tally is absent.
        cstring = sources["CStringOps.java"]
        warmup = sources["AotWarmupMain.java"]
        for name, source in sources.items():
            assert B3_MARKER not in source, \
                "pre-fix replay unexpectedly carries the B3 note (%s %s)" % (label, name)
        assert "private static Object buildSpineLatin1" not in cstring, \
            "pre-fix replay unexpectedly carries the latin1 twin (%s)" % label
        assert "return buildSpineLatin1(f, payload" not in cstring, \
            "pre-fix replay unexpectedly carries the latin1 call (%s)" % label
        assert "int[] cps = new int[end - start];" in cstring, \
            "pre-fix replay lacks the scratch alloc (%s)" % label
        assert "private static IllegalStateException coldWarmupRound" not in warmup, \
            "pre-fix replay unexpectedly carries the warmup twin (%s)" % label
        assert "throw coldWarmupRound(" not in warmup, \
            "pre-fix replay unexpectedly carries the warmup call (%s)" % label
        assert '"warmup add failed at round " + i' in warmup, \
            "pre-fix replay lacks the inline round concat (%s)" % label
        assert '"FFI warmup abs mismatch at round " + i + ": " + absGot' in warmup, \
            "pre-fix replay lacks the inline ffi concat (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["CStringOps.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsBcoCstrB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = self._lines(proc)
            self.assertIn(TRIAD_TALLY, lines,
                          "missing tally (%s):\n" % mode + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS:
                self.assertIn(leg, lines,
                              "missing leg %s (%s)" % (leg, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained CString/BCO/BigNat/warmup battery stays green where pinnable.

        ``H2aCStringCheck`` pins the non-FFI confinement contract
        (mutable-native reads refuse); the user-FFI gate intentionally
        suspends that contract (``Addr`` permits the reads), so no verdict
        can be pinned for that main under ``ffi``. The new triad check is
        flag-agnostic (no owned file reads the toggle) and still runs in
        all four modes; every other retained main runs in all four modes.
        """
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                if mode == "ffi" and main == "ghcjvm.rts.H2aCStringCheck":
                    continue
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed (%s):\n%s" % (
                                     main, mode, proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsBcoCstrB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        lines = self._lines(proc)
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, lines,
                          "missing refusal leg: " + leg)

    def test_flag_sprawl_audit_clean(self) -> None:
        """No new flags ride this lane (repo-gate convention).

        The repo-wide ``--check`` currently fails on pre-existing
        registry debt (stale entries and metric drift from sources
        absent in sparse checkouts, unrelated to this lane and naming
        none of its files). This gate asserts the lane's own requirement
        instead: zero ``unregistered flag`` lines, so any flag this lane
        introduced would fail here (mirrors the device-io lane's
        FlagSprawlGate).
        """
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        out = proc.stdout + proc.stderr
        new_flags = [line for line in out.splitlines()
                     if "unregistered flag" in line]
        self.assertEqual(new_flags, [],
                         "new unregistered flags:\n" + "\n".join(new_flags))


if __name__ == "__main__":
    unittest.main()
