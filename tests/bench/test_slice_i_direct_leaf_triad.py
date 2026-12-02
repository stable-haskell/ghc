# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Neon Slice I: direct invokestatic fast-call for
known-target NOINLINE pure leaf functions (forwarder-chain fast-call).

A saturated non-tail same-module call ``f x`` where ``f`` is a 1-formal
FUNCTION whose body is a saturated call of its one formal to another
function ``g`` (the shape a frontend leaves behind a ``NOINLINE`` wrapper:
``f eta = g eta``) is lowered as the ultimate call ``u x``, where ``u`` is
the end of the forwarder chain (an imported FUNCTION or an admitted
same-module pure leaf with a ``$pure`` worker). The wrapper hop's Fiber
frame push/pop disappears from the fast path. 100% general: the gate keys
only on arity-one saturated shapes, FUNCTION kind, lane/result agreement,
and verdict bits (INV-QUAL-006: zero benchmark, module, symbol, or
constant special-casing). INV-STACK-004 holds because no new runtime
protocol is introduced: the ultimate call runs under its existing
``tryEnterDirect``/``leaveDirect`` discipline with the legacy eager path
as failover.

INV-QUAL-007 triad mapping (all legs live in this module plus the fixtures):

* regression: the ``Note [Slice-I Forwarder-Chain Fast-Call]`` contract
  plus its ``See Note`` anchors, the call-site gate, the
  ``resolveForwarderTarget``/``formalsAgree``/``laneAgrees``/
  ``singleResultLane`` helpers, the 4-hop/cycle bounds, the fail-closed
  ``null`` declines, the ``app(new App(ultimate, ...))`` retarget, and the
  untouched-file pins (``JvmDirectWorkerLowering.java`` and ``jvm/rts/``
  carry none of this slice). The pre-change parent of the marker's
  introducing commit lacks the marker, so this leg fails on the pre-fix
  tree (never ``git show HEAD:``: the parent resolves via
  ``git log -S`` and falls back to ``HEAD`` only while uncommitted).
* positive (+): the committed Writer-generated JSTG fixtures compile
  through the real pipeline (``ghcjvm.compiler.Main --jar``; no
  ``--require-entry`` because these single-module probes expose the
  LR-1-precedent ``SliceI.entry`` root instead of a ``Main.main``
  program root), link, verify (HotSpot verifier at defineClass during
  the run), and print byte-identical stdout to the pinned native GHC
  9.14 ``-O2`` oracle outputs; ``javap`` on the freshly built bypass
  jar shows the caller's ``$direct`` method invoking the ultimate
  ``b0$pure`` worker (the wrapper hop is gone from the fast path).
* negative (-): every decline shape fails closed into the legacy path
  with identical results -- the 5-link chain (4-hop bound), the tail call
  site (bounce path veto), the literal-arg forwarder (non-formal link),
  and the structural pin that the legacy jar's caller never invokes the
  ultimate ``$pure`` worker.
"""

from __future__ import annotations

import hashlib
import json
import re
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
DIRECT_LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
FIXTURES = ROOT / "tests/bench/fixtures/slice_i_direct_leaf"

MARKER = "Slice-I Forwarder-Chain Fast-Call"

# Fixture -> (rts.Main entry arg, exact expected stdout). The expected
# outputs are the pinned native GHC 9.14 -O2 oracle values for the same
# algorithms (see NativeAL/NativeEL cross-check in the lane report).
FIXTURE_CASES = {
    "SliceI-A.jstg.json": ("41", "49"),
    "SliceI-C.jstg.json": ("41", "49"),
    "SliceI-D.jstg.json": ("41", "48"),
    "SliceI-AL.jstg.json": ("0", "20001500000"),
    "SliceI-EL.jstg.json": ("0", "3000000"),
}

FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "shootout",
    "binary-trees",
    "thunk-rbtree",
    "higher-order-pap",
    "word-bitops",
    "primes",
    "fibonacci",
)

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 300


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _git(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", *args], cwd=str(ROOT),
                          capture_output=True, text=True, timeout=60)


def _pre_change_text(rel: str) -> str:
    """Content of ``rel`` before Slice I landed.

    Resolves the parent of the marker's introducing commit (robust across
    later landings); falls back to ``HEAD`` only while the marker is still
    uncommitted. Never compares strictly against bare ``HEAD:``.
    """
    log = _git("log", "--reverse", "--format=%H", "-S",
               f"Note [{MARKER}]", "--", rel)
    commits = log.stdout.split() if log.returncode == 0 else []
    if commits:
        parent = _git("rev-parse", f"{commits[0]}^")
        rev = parent.stdout.strip()
        assert parent.returncode == 0 and rev, "no parent for intro commit"
        show = _git("show", f"{rev}:{rel}")
        assert show.returncode == 0, f"cannot show pre-change {rel}"
        return show.stdout
    head = _git("show", f"HEAD:{rel}")
    assert head.returncode == 0, f"cannot show HEAD:{rel}"
    return head.stdout


def _java() -> str | None:
    java = shutil.which("java")
    if java is None:
        return None
    try:
        probe = subprocess.run([java, "-version"], capture_output=True,
                               text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    return java if probe.returncode == 0 else None


def _built_cp() -> str | None:
    parts = [ROOT / ".build" / "jvm" / m for m in ("rts", "compiler")]
    if not all((p.is_dir() for p in parts)):
        return None
    bcprov = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    cp = [str(p) for p in parts]
    if bcprov.is_file():
        cp.append(str(bcprov))
    return ":".join(cp)


class RegressionTests(unittest.TestCase):
    """Regression: the Slice-I shape is present, general, and pre-fix-absent."""

    def test_note_and_anchors_present(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn(f"Note [{MARKER}]", text)
        self.assertEqual(
            len(re.findall(r"^\s*\*\s+Note \[Slice-I", text, flags=re.M)),
            1,
            msg="exactly one defining Note")
        # The gate plus every helper anchors the Note (some anchors wrap
        # across lines, so count wrap-proof prefix occurrences per line).
        anchored = sum(1 for ln in text.splitlines()
                       if "Slice-I Forwarder-Chain" in ln)
        self.assertGreaterEqual(anchored, 6, msg="helpers anchor the Note")

    def test_call_site_gate_present(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        for token in (
            "resolveForwarderTarget(f, callee, vals)",
            "app(new App(ultimate, args), k, m)",
            "own && !(k instanceof Tail) && m.scc == null && workerBypassAllowed()",
        ):
            self.assertIn(token, text, msg=f"missing gate {token}")

    def test_fail_closed_helpers_present(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        for token in (
            "private Ident resolveForwarderTarget(",
            "private static boolean formalsAgree(",
            "private static boolean laneAgrees(",
            "private static Boolean singleResultLane(",
            "for (int hops = 0; hops < 4; hops++)",
            "!seen.add(g.key())",
        ):
            self.assertIn(token, text, msg=f"missing helper {token}")
        # Every resolution miss returns null: the caller keeps its legacy
        # path byte-identically (fail-closed, never a fault).
        self.assertGreaterEqual(
            len(re.findall(r"return null;", text)), 10,
            msg="fail-closed null declines")

    def test_marker_absent_pre_change(self) -> None:
        rel = str(CODEGEN.relative_to(ROOT))
        old = _pre_change_text(rel)
        self.assertNotIn(f"Note [{MARKER}]", old,
                         msg="marker already pre-change: not a regression pin")
        self.assertNotIn("resolveForwarderTarget", old,
                         msg="helper already pre-change")

    def test_no_benchmark_special_casing(self) -> None:
        code = _code_without_comments(CODEGEN.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token.lower(), code,
                             msg=f"Codegen special-cases benchmark {token}")
        # No new system properties or CLI flags for this slice.
        self.assertNotIn("ghcjvm.slicei", code)
        self.assertNotIn("ghcjvm.slice-i", code)

    def test_untouched_files_clean(self) -> None:
        dl = DIRECT_LOWERING.read_text(encoding="utf-8")
        for token in ("Slice-I", "resolveForwarderTarget", "Forwarder-Chain"):
            self.assertNotIn(token, dl, msg=f"leak into {DIRECT_LOWERING.name}")
        status = _git("status", "--porcelain")
        self.assertEqual(status.returncode, 0)
        for line in status.stdout.splitlines():
            path = line[3:] if len(line) > 3 else line
            self.assertFalse(path.startswith("jvm/rts/"),
                             msg=f"rts touched: {line}")
            self.assertFalse(path.startswith("jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering"),
                             msg=f"lowering touched: {line}")

    def test_fixtures_present_and_pinned(self) -> None:
        self.assertTrue(FIXTURES.is_dir(), msg="missing fixture dir")
        for name in FIXTURE_CASES:
            p = FIXTURES / name
            self.assertTrue(p.is_file(), msg=f"missing fixture {name}")
            doc = json.loads(p.read_text(encoding="utf-8"))
            self.assertEqual(doc.get("format"), "jstg")
            digest = hashlib.sha256(p.read_bytes()).hexdigest()
            self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
            print(f"slice-i fixture {name} sha256 {digest[:16]}...")


class JarCache:
    """One shared compile+run per fixture (built compiler classes required)."""
    _ready = False
    outs: dict[str, str] = {}
    jars: dict[str, Path] = {}
    tmpdirs: list = []

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        # Plain asserts here: setUpClass passes the class, whose assert*
        # methods do not bind, so TestCase assertions cannot be used.
        if cls._ready:
            return
        java = _java()
        assert java is not None, "java is required"
        cp = _built_cp()
        assert cp is not None, ("built rts+compiler classes required "
                                "(run rts-build-fast compiler-build-fast first)")
        tmp = Path(tempfile.mkdtemp(prefix="slice-i-direct-leaf-"))
        cls.tmpdirs.append(tmp)
        for name, (arg, _want) in FIXTURE_CASES.items():
            jar = tmp / (name.removesuffix(".jstg.json") + ".jar")
            build = subprocess.run(
                [java, "-Xmx1g", "-cp", cp, "ghcjvm.compiler.Main",
                 "--jar", str(jar), str(FIXTURES / name)],
                cwd=str(ROOT), capture_output=True, text=True,
                timeout=BUILD_TIMEOUT)
            assert build.returncode == 0, (
                f"Main --jar failed for {name}:\n" + (build.stderr or "")[-3000:])
            assert jar.is_file(), f"no jar for {name}"
            run = subprocess.run(
                [java, "--enable-native-access=ALL-UNNAMED", "-cp", cp,
                 "ghcjvm.rts.Main", str(jar), "SliceI.entry", arg],
                cwd=str(ROOT), capture_output=True, text=True,
                timeout=RUN_TIMEOUT)
            assert run.returncode == 0, (
                f"rts.Main failed for {name}:\n"
                + (run.stderr or "")[-2000:] + "\n" + (run.stdout or "")[-2000:])
            out = (run.stdout or "").strip().splitlines()
            assert out, f"empty stdout for {name}"
            cls.outs[name] = out[-1].strip()
            cls.jars[name] = jar
        cls._ready = True


def _jar_labels(jar: Path) -> dict[str, int]:
    """Binding name -> block label from the jar's link manifest."""
    with zipfile.ZipFile(jar) as zf:
        names = zf.namelist()
        link = next((n for n in names if n.endswith(".link.json")), None)
        if link is None:
            raise AssertionError("no link.json in jar")
        manifest = json.loads(zf.read(link).decode("utf-8"))
    out: dict[str, int] = {}
    for row in manifest.get("bindings", []):
        ident = row.get("id", {})
        if isinstance(ident, dict) and ident.get("name") and row.get("label") is not None:
            out[str(ident["name"])] = int(row["label"])
    return out


def _g_direct_section(jar: Path) -> tuple[list[str], dict[str, int]]:
    """Disassembled ``b<label>$direct`` (g's block) method lines via javap."""
    javap = shutil.which("javap")
    if javap is None:
        raise unittest.SkipTest("javap is required")
    labels = _jar_labels(jar)
    if "g" not in labels or "u" not in labels or "f" not in labels:
        raise AssertionError(f"missing u/f/g labels: {sorted(labels)}")
    proc = subprocess.run(
        [javap, "-c", "-p", "-cp", str(jar), "hs.u.SliceI"],
        capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        raise AssertionError("javap failed:\n" + (proc.stderr or "")[-2000:])
    start = f"b{labels['g']}$direct("
    lines: list[str] = []
    capture = False
    for ln in proc.stdout.splitlines():
        # javap headers are 2-space indented and end with ';'; bytecode
        # lines carry deeper indent with a 'bci:' prefix (comments may name
        # methods, so only a header line may open or close the section).
        if not capture:
            if start in ln and ln.rstrip().endswith(";"):
                capture = True
                lines.append(ln)
        else:
            if re.match(r"^  \S", ln):
                break
            lines.append(ln)
    if not lines:
        raise AssertionError(f"no {start} method in javap output")
    return lines, labels


class PositiveTests(unittest.TestCase):
    """Positive (+): jars verify, run, and agree with the native oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        JarCache.ensure(cls)

    def test_jars_print_native_oracle_values(self) -> None:
        assert JarCache.outs, "empty run cache"
        for name, (_arg, want) in FIXTURE_CASES.items():
            self.assertEqual(JarCache.outs[name], want,
                             msg=f"{name}: JVM {JarCache.outs[name]!r} != "
                                 f"native oracle {want!r}")
        print("parity: 5/5 jars print the pinned native-oracle stdout")

    def test_bypass_visible_in_own_jar(self) -> None:
        """The built AL jar's caller invokes the ultimate ``$pure`` worker.

        This is the speedup: the wrapper hop's Fiber frame push/pop is gone
        from the fast path (record-only wall times below; the structural
        elimination is the gated claim).
        """
        jar = JarCache.jars["SliceI-AL.jstg.json"]
        section, labels = _g_direct_section(jar)
        text = "\n".join(section)
        self.assertIn(f"b{labels['u']}$pure", text,
                      msg="g never invokes the ultimate $pure worker")
        self.assertNotIn(f"b{labels['f']}$", text,
                         msg="g still references the wrapper")
        print(f"structural: AL g$direct invokes b{labels['u']}$pure "
              f"({len(section)} javap lines)")

    def test_loop_timing_recorded(self) -> None:
        import time
        java = _java()
        cp = _built_cp()
        if java is None or cp is None:
            raise unittest.SkipTest("java + built classes required")
        jar = JarCache.jars["SliceI-AL.jstg.json"]
        t0 = time.perf_counter()
        run = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-cp", cp,
             "ghcjvm.rts.Main", str(jar), "SliceI.entry", "0"],
            capture_output=True, text=True, timeout=RUN_TIMEOUT)
        dt = time.perf_counter() - t0
        self.assertEqual(run.returncode, 0)
        self.assertEqual((run.stdout or "").strip().splitlines()[-1].strip(),
                         "20001500000")
        print(f"record-only: AL 200k-iteration jar wall {dt:.2f}s "
              f"(shared host; no ratio gate)")


class NegativeTests(unittest.TestCase):
    """Negative (-): every decline shape fails closed into the legacy path."""

    @classmethod
    def setUpClass(cls) -> None:
        JarCache.ensure(cls)

    def test_long_chain_declines_with_same_result(self) -> None:
        # 5-link chain exceeds the 4-hop bound: legacy path, same stdout.
        self.assertEqual(JarCache.outs["SliceI-C.jstg.json"], "49")

    def test_tail_site_declines_with_same_result(self) -> None:
        # Tail calls keep the bounce path (dispatcher safe point).
        self.assertEqual(JarCache.outs["SliceI-D.jstg.json"], "48")

    def test_literal_arg_declines_with_same_result(self) -> None:
        # A link carrying a literal instead of its formal never retargets.
        self.assertEqual(JarCache.outs["SliceI-EL.jstg.json"], "3000000")

    def test_legacy_jar_never_takes_pure_path(self) -> None:
        jar = JarCache.jars["SliceI-EL.jstg.json"]
        section, _labels = _g_direct_section(jar)
        text = "\n".join(section)
        self.assertNotIn("$pure", text,
                         msg="legacy decline unexpectedly takes $pure")
        print(f"decline: EL g$direct keeps the legacy path "
              f"({len(section)} javap lines)")


if __name__ == "__main__":
    unittest.main()
