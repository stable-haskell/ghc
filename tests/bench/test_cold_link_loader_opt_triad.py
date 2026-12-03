# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``perf-cold-link-loader-opt``.

Neon 06:05 JFR + job-0834 cold startup attribution (``fib``, ``tak``,
``higher-order-pap``): ``Loader.directWorkerOwners``, ``ClassReaderImpl``,
``ClassImpl.<init>``, ``StackMapGenerator``,
``ConstantUtils.skipOverFieldSignature`` and ``Loader.check`` dominate cold
link. The per-class ``ClassFile.of().parse`` + Class-File-API ``verify``
is mandatory safety work (never skipped); the avoidable share is
repetition: every checked module re-pays one full ``MethodTypeDesc`` /
``ClassDesc`` parse per distinct lane descriptor (the same
``(Lghcjvm/rts/Fiber;...)`` shapes recur in every class of a cold link),
plus one ``prefix + "$"`` concatenation per constant-pool class entry.

The repair (``Loader.java`` only):

* a process-wide cache of descriptor strings whose pass is proven
  prefix-independent (sentinel-prefix probe, FFI-switch off, passes
  only, refusals never recorded, capped size); and
* allocation-free ``startsWithDollar`` prefix checks in the per-entry
  allowlist paths.

Explicitly ruled out (safety): skipping the JDK ``verify`` on
digest-matching bytes, reusing a parsed ``ClassModel`` across the
define boundary, and fusing the ``directWorkerOwners`` constant-pool
pass into the allowlist pass (both stay exactly as before, so refusal
order is bit-identical). ``Loader.check`` still parses and verifies
every class exactly once; ``noteChecked`` still skips only the
byte-identical define-time re-parse.

INV-QUAL-007 triad mapping:

* regression: the new shapes (``PREFIX_FREE_DESCRIPTORS``,
  ``SENTINEL_PREFIX``, the test-only size/reset seams, the
  ``startsWithDollar`` allowlist call sites) are asserted present
  post-fix and asserted absent at the pre-change parent resolved via
  ``git log --reverse --format=%P -S <marker>`` (``HEAD`` while the fix
  is uncommitted, never a bare ``HEAD:`` once committed).
* positive (+): the cache contract as a pure model (first-compute,
  repeat-skip, abort-on-refusal) plus live legs — the committed
  ``ColdLinkLoaderOptCheck`` (15 assertions), the dispatcher/linker
  audit checks (``Slot12PapDispatcherSub2xCheck``,
  ``LinkerStaticAdmissionCheck``,
  ``LinkerUnplannedImportRefusalCheck``), the cold-link checks
  (``Wave33DColdLazyLinkCheck``, ``Wave33GColdStartupFastLinkCheck``,
  ``HostVmFfiRtsAndLoaderCheck``), ``SelfCheck``, and a pre/post A/B
  over a real compiler-emitted corpus (143 ``hs/`` classes from a
  packaged program jar) plus a synthetic cold-scale corpus: per-class
  verdicts and ``checkCalls`` are byte-identical between the pre-change
  and post-change ``Loader``.
* negative (-): every refusal is preserved bit-for-bit (the A/B asserts
  identical verdict rows including truncation; the Java check pins exact
  messages for malformed descriptors, bad superclasses, disallowed
  references, foreign-prefix descriptors, and corrupt magic); no
  benchmark token appears in the lane files (INV-QUAL-006); the
  ``fib``/``tak``/``wheel-sieve1`` benchmark sources stay unmodified
  (INV-TEST-004); and no check, oracle, threshold, or assertion is
  weakened (INV-TEST-003: the deep-triad pins all still hold).

A/B scope note: full packaged-program cold wall-clock A/B (rebuilding
the whole toolchain and re-running packaged ``fib``/``tak``/
``wheel-sieve1`` end to end) is out of slice scope; this triad pins the
mechanism instead — identical link verdicts on real compiler-emitted
bytes plus cache engagement — with zero wall-clock assertions. This
module never skips: an unavailable JVM leg fails loudly instead of
passing vacuously.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOADER = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"
WIRED = ROOT / "jvm/rts/src/ghcjvm/rts/WiredImage.java"
CONDY = ROOT / "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ColdLinkLoaderOptCheck.java"
LANE_FILES = (LOADER, LINKER, WIRED, CONDY, CHECK)

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (LOADER, "PREFIX_FREE_DESCRIPTORS"),
    (LOADER, "SENTINEL_PREFIX"),
    (LOADER, "prefixFreeDescriptorCacheSizeForTests"),
    (LOADER, "resetPrefixFreeDescriptorCacheForTests"),
    (LOADER, "Cold-link: startsWithDollar keeps the verdict identical"),
    (LOADER, "startsWithDollar(name, prefix)"),
    (LOADER, "prefix-independence probe"),
    (CHECK, "ColdLinkLoaderOptCheck"),
    (CHECK, "cold-link-loader-opt-checks"),
    (CHECK, "prefix-dependent descriptor refuses under foreign prefix"),
)

# Safety pins that must stay exactly as specified (INV-TEST-003: the lane
# weakens no check, oracle, refusal, or verifier).
INVARIANT_PINS = (
    (LOADER, "private static java.util.Set<String> directWorkerOwners("),
    (LOADER, "private static void checkDirectWorkers("),
    (
        LOADER,
        "List<VerifyError> errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model);",
    ),
    (LOADER, "checkCalls++;"),
    (LOADER, "void noteChecked(String internalName, String modulePrefix) {"),
    (LOADER, "Refused strings are never recorded"),
    (
        LOADER,
        'throw new Rejected(owner + ": malformed descriptor " + desc);',
    ),
    (
        LOADER,
        'throw new Rejected(internalName + ": superclass must be ghcjvm/rts/Code, got " + superInternal);',
    ),
    (
        LOADER,
        '", outside its module, the runtime allowlist and the java.lang allowlist");',
    ),
    (LOADER, "private static void descriptor(String owner, String prefix, String desc) throws Rejected {"),
)

# New-logic regions that must carry zero benchmark tokens (INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "criterion",
    "dacapo",
    "renaissance",
    "specjvm",
    "takeuchi",
    "fibonacci",
)

LIVE_CHECKS = (
    "ghcjvm.rts.ColdLinkLoaderOptCheck",
    "ghcjvm.rts.Slot12PapDispatcherSub2xCheck",
    "ghcjvm.rts.LinkerStaticAdmissionCheck",
    "ghcjvm.rts.LinkerUnplannedImportRefusalCheck",
    "ghcjvm.rts.Wave33DColdLazyLinkCheck",
    "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
    "ghcjvm.rts.HostVmFfiRtsAndLoaderCheck",
)

# Benchmark programs named by the lane A/B (sources stay read-only).
BENCH_SOURCES = (
    "benchmarks/suite/tier1/fib/Main.hs",
    "benchmarks/suite/tier1/fib/bench.json",
    "benchmarks/suite/tier1/tak/Main.hs",
    "benchmarks/suite/tier1/tak/bench.json",
    "benchmarks/suite/tier2/wheel-sieve1/Main.hs",
    "benchmarks/suite/tier2/wheel-sieve1/bench.json",
)

# Real compiler-emitted corpus for the verdict-identity A/B.
REAL_CORPUS_JAR = Path(
    "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/jar-hello-stage/hello205.jar"
)

AB_PROBE = r"""
package ghcjvm.rts;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/** A/B verdict probe: Loader.check over a manifest of class files. */
public final class ColdLinkAbProbe {
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);
    List<String> manifest = Files.readAllLines(Path.of(args[1]));
    List<String> rows = new ArrayList<>();
    Loader.resetCheckCallsForTests();
    String firstInternal = null;
    String firstPrefix = null;
    byte[] firstBytes = null;
    for (String line : manifest) {
      if (line.isEmpty()) continue;
      String[] parts = line.split("\t");
      String internal = parts[0];
      String prefix = parts[1];
      byte[] bytes = Files.readAllBytes(dir.resolve(parts[2]));
      if (firstBytes == null) {
        firstBytes = bytes;
        firstInternal = internal;
        firstPrefix = prefix;
      }
      try {
        Loader.check(internal, prefix, bytes);
        rows.add("PASS " + internal);
      } catch (Loader.Rejected r) {
        rows.add("REFUSED " + internal + " " + r.getMessage());
      }
    }
    // Truncated bytes must refuse on both revisions alike.
    byte[] trunc = java.util.Arrays.copyOf(firstBytes, firstBytes.length - 16);
    try {
      Loader.check(firstInternal, firstPrefix, trunc);
      rows.add("TRUNC UNEXPECTED-PASS");
    } catch (Loader.Rejected r) {
      rows.add("TRUNC refused " + r.getMessage());
    } catch (Throwable t) {
      rows.add("TRUNC refused " + t);
    }
    rows.add("total-calls=" + Loader.checkCallsForTests());
    StringBuilder sb = new StringBuilder("[");
    for (int i = 0; i < rows.size(); i++) {
      if (i > 0) sb.append(",");
      sb.append("\"");
      for (int k = 0; k < rows.get(i).length(); k++) {
        char ch = rows.get(i).charAt(k);
        if (ch == '"' || ch == '\\') sb.append('\\');
        sb.append(ch);
      }
      sb.append("\"");
    }
    System.out.println(sb.append("]").toString());
  }
}
"""


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("live JVM leg unavailable: no java on PATH")
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60
        )
    except Exception as exc:  # noqa: BLE001
        raise AssertionError(f"live JVM leg unavailable: java probe failed: {exc}")
    if probe.returncode != 0:
        raise AssertionError("live JVM leg unavailable: java -version failed")
    return java


def _javac_or_fail() -> str:
    javac = shutil.which("javac")
    if javac is None:
        raise AssertionError("live JVM leg unavailable: no javac on PATH")
    return javac


def _build_modules() -> None:
    import os

    env = dict(os.environ)
    for module in ("rts", "rts-test"):
        out = subprocess.run(
            ["python3", "scripts/jvm_module_build_fast.py", module],
            capture_output=True,
            text=True,
            timeout=600,
            cwd=str(ROOT),
            env=env,
        )
        if out.returncode != 0:
            raise AssertionError(
                f"{module} build failed:\n" + out.stdout[-4000:] + out.stderr[-4000:]
            )


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` and takes the
    first line's first parent; an empty result means the marker is
    uncommitted, so the pre-change tree is ``HEAD``. Never a bare
    ``HEAD:`` once committed.
    """
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", marker, "--", str(path)],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    lines = [line for line in proc.stdout.splitlines() if line.strip()]
    if not lines:
        return "HEAD"
    return lines[0].split()[0]


def _exists_at(rev: str, path: Path) -> bool:
    proc = subprocess.run(
        ["git", "cat-file", "-e", f"{rev}:{path}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    return proc.returncode == 0


def _show_at(rev: str, path: Path) -> str:
    proc = subprocess.run(
        ["git", "show", f"{rev}:{path}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(f"git show {rev}:{path} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _run_check(java: str, main: str, extra_cp: str = "") -> str:
    classpath = str(ROOT / ".build/jvm/rts") + ":" + str(
        ROOT / ".build/jvm/rts-test"
    )
    if extra_cp:
        classpath = extra_cp + ":" + classpath
    proc = subprocess.run(
        [java, "-Xmx1g", "-cp", classpath, main],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"{main} failed:\n" + proc.stdout[-3000:] + proc.stderr[-3000:]
        )
    return proc.stdout.strip().splitlines()[-1]


class LoaderOptRegressionPinsTests(unittest.TestCase):
    def test_new_shapes_present(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                parent = _pre_change_parent(pin, path)
                if not _exists_at(parent, path.relative_to(ROOT)):
                    continue  # new lane file: trivially absent pre-change
                body = _show_at(parent, path.relative_to(ROOT))
                self.assertNotIn(
                    pin, body,
                    f"pin already present at pre-change {parent}",
                )


class LoaderOptGeneralityTests(unittest.TestCase):
    def test_cache_contract_model(self) -> None:
        # Pure model of the committed contract: first occurrence computes
        # under the real prefix, repeats of prefix-free passes skip, the
        # sentinel probe gates cross-class replay, refusals abort without
        # recording.
        computed: list[str] = []
        shared: set[str] = set()

        def sentinel_passes(desc: str) -> bool:
            return "hs/" not in desc

        def validate(desc: str, per_call: set[str]) -> None:
            if desc in per_call or desc in shared:
                return
            computed.append(desc)
            if desc == "bad":
                raise ValueError("refused: bad")
            per_call.add(desc)
            if sentinel_passes(desc):
                shared.add(desc)

        first: set[str] = set()
        for _ in range(300):
            validate("(Lghcjvm/rts/Fiber;)I", first)
        self.assertEqual(computed, ["(Lghcjvm/rts/Fiber;)I"])
        self.assertIn("(Lghcjvm/rts/Fiber;)I", shared)
        second: set[str] = set()
        validate("(Lghcjvm/rts/Fiber;)I", second)
        self.assertEqual(len(computed), 1)
        with self.assertRaises(ValueError):
            validate("bad", set())
        self.assertNotIn("bad", shared)
        # A prefix-dependent pass is valid locally but never shared.
        third: set[str] = set()
        validate("(Lhs/opt/P;)V", third)
        self.assertIn("(Lhs/opt/P;)V", third)
        self.assertNotIn("(Lhs/opt/P;)V", shared)

    def test_live_audit_checks(self) -> None:
        java = _java_or_fail()
        _build_modules()
        for main in LIVE_CHECKS:
            with self.subTest(check=main):
                line = _run_check(java, main)
                self.assertTrue(line, f"{main} printed no summary")

    def test_self_check(self) -> None:
        java = _java_or_fail()
        _build_modules()
        proc = subprocess.run(
            [java, "-Xmx2g", "-cp",
             str(ROOT / ".build/jvm/rts") + ":" + str(ROOT / ".build/jvm/rts-test"),
             "ghcjvm.rts.SelfCheck"],
            capture_output=True, text=True, timeout=1200, cwd=str(ROOT),
        )
        self.assertEqual(
            proc.returncode, 0,
            "SelfCheck failed:\n" + proc.stdout[-3000:] + proc.stderr[-3000:],
        )
        self.assertNotIn("FAIL ", proc.stdout)


class LoaderOptAbTests(unittest.TestCase):
    def _stage_corpus(self, work: Path) -> tuple[Path, Path]:
        """Stage real + synthetic cold-scale corpus; return (dir, manifest)."""
        corpus = work / "corpus"
        corpus.mkdir()
        manifest: list[str] = []
        # Real compiler-emitted classes (read-only input; never modified).
        if not REAL_CORPUS_JAR.is_file():
            raise AssertionError(
                f"real-corpus jar unavailable: {REAL_CORPUS_JAR}"
            )
        tops: set[str] = set()
        names: list[str] = []
        with zipfile.ZipFile(REAL_CORPUS_JAR) as jar:
            for info in jar.infolist():
                if info.is_dir() or not info.filename.endswith(".class"):
                    continue
                if not info.filename.startswith("hs/"):
                    continue
                internal = info.filename[: -len(".class")]
                names.append(internal)
                if "$" not in internal:
                    tops.add(internal)
        if not names:
            raise AssertionError("real corpus has no hs/ classes")
        for internal in sorted(names):
            if "$" in internal:
                prefix = None
                for top in sorted(tops, key=len, reverse=True):
                    if internal.startswith(top + "$"):
                        prefix = top
                        break
                if prefix is None:
                    prefix = internal.split("$")[0]
            else:
                prefix = internal
            rel = internal.replace("/", "__") + ".class"
            with zipfile.ZipFile(REAL_CORPUS_JAR) as jar:
                (corpus / rel).write_bytes(
                    jar.read(internal + ".class")
                )
            manifest.append(f"{internal}\t{prefix}\t{rel}")
        real_count = len(manifest)
        # Synthetic cold-scale corpus: three lane-shape groups sharing the
        # exact structural descriptors every cold link repeats.
        synth = self._synthetic_modules(corpus, len(manifest))
        manifest.extend(synth)
        manifest_path = work / "manifest.tsv"
        manifest_path.write_text("\n".join(manifest) + "\n", encoding="utf-8")
        self.assertGreater(real_count, 100, "real corpus too small for A/B")
        return corpus, manifest_path

    def _synthetic_modules(self, corpus: Path, start: int) -> list[str]:
        """Emit cold-scale synthetic modules via the committed Java check's
        assembler shape (raw bytes, no constant-API touch)."""
        java = _java_or_fail()
        javac = _javac_or_fail()
        gen = corpus.parent / "gen"
        gen.mkdir()
        (gen / "Synth.java").write_text(_SYNTH_GEN, encoding="utf-8")
        gen_classes = gen / "classes"
        gen_classes.mkdir()
        cp = str(ROOT / ".build/jvm/rts")
        compile_proc = subprocess.run(
            [javac, "-cp", cp, "-d", str(gen_classes), str(gen / "Synth.java")],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        if compile_proc.returncode != 0:
            raise AssertionError(
                "synth generator compile failed:\n"
                + compile_proc.stdout[-3000:]
                + compile_proc.stderr[-3000:]
            )
        run_proc = subprocess.run(
            [java, "-cp", cp + ":" + str(gen_classes), "Synth", str(corpus)],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        if run_proc.returncode != 0:
            raise AssertionError(
                "synth generator run failed:\n"
                + run_proc.stdout[-3000:]
                + run_proc.stderr[-3000:]
            )
        rows = json.loads(run_proc.stdout.strip().splitlines()[-1])
        out: list[str] = []
        for internal, prefix, rel in rows:
            out.append(f"{internal}\t{prefix}\t{rel}")
        self.assertGreaterEqual(len(out), 120, "synthetic corpus too small")
        return out

    def _run_ab_probe(self, java: str, corpus: Path, manifest: Path,
                      pre_classes: str | None) -> list[str]:
        cp = str(ROOT / ".build/jvm/rts")
        if pre_classes:
            cp = pre_classes + ":" + cp
        proc = subprocess.run(
            [java, "-Xmx1g", "-cp", cp + ":" + str(corpus.parent / "probe-classes"),
             "ghcjvm.rts.ColdLinkAbProbe", str(corpus), str(manifest)],
            capture_output=True, text=True, timeout=900, cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise AssertionError(
                "A/B probe run failed:\n"
                + proc.stdout[-3000:]
                + proc.stderr[-3000:]
            )
        try:
            rows = json.loads(proc.stdout.strip().splitlines()[-1])
        except (ValueError, IndexError) as exc:
            raise AssertionError(
                f"probe emitted no JSON verdict: {exc}\n{proc.stdout[-2000:]}"
            )
        return rows

    def _build_pre_loader(self, work: Path) -> str:
        """Compile the pre-change Loader against the current RTS."""
        java = _java_or_fail()
        javac = _javac_or_fail()
        src = work / "pre" / "ghcjvm" / "rts"
        src.mkdir(parents=True)
        body = _show_at("HEAD", Path("jvm/rts/src/ghcjvm/rts/Loader.java"))
        if "PREFIX_FREE_DESCRIPTORS" in body:
            raise AssertionError(
                "HEAD tree already contains the lane marker; pre/post are identical"
            )
        (src / "Loader.java").write_text(body, encoding="utf-8")
        cls = work / "pre-classes"
        cls.mkdir()
        proc = subprocess.run(
            [javac, "-J-Xmx1g", "--release", "25", "-Xlint:all",
             "-cp", str(ROOT / ".build/jvm/rts"),
             "-d", str(cls), str(src / "Loader.java")],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise AssertionError(
                "pre-change Loader compile failed:\n"
                + proc.stdout[-3000:]
                + proc.stderr[-3000:]
            )
        return str(cls)

    def test_ab_verdict_identity_real_and_synthetic(self) -> None:
        java = _java_or_fail()
        _build_modules()
        work = Path(tempfile.mkdtemp(prefix="cold-link-ab-"))
        probe_src = work / "probe" / "ghcjvm" / "rts"
        probe_src.mkdir(parents=True)
        (probe_src / "ColdLinkAbProbe.java").write_text(AB_PROBE, encoding="utf-8")
        probe_classes = work / "probe-classes"
        probe_classes.mkdir()
        javac = _javac_or_fail()
        compile_proc = subprocess.run(
            [javac, "-cp", str(ROOT / ".build/jvm/rts"),
             "-d", str(probe_classes),
             str(probe_src / "ColdLinkAbProbe.java")],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        if compile_proc.returncode != 0:
            raise AssertionError(
                "A/B probe compile failed:\n"
                + compile_proc.stdout[-3000:]
                + compile_proc.stderr[-3000:]
            )
        corpus, manifest = self._stage_corpus(work)
        pre_classes = self._build_pre_loader(work)
        pre_rows = self._run_ab_probe(java, corpus, manifest, pre_classes)
        post_rows = self._run_ab_probe(java, corpus, manifest, None)
        self.assertEqual(len(pre_rows), len(post_rows), (pre_rows[-3:], post_rows[-3:]))
        for pre_row, post_row in zip(pre_rows, post_rows):
            self.assertEqual(post_row, pre_row)
        passes = [r for r in post_rows if r.startswith("PASS ")]
        self.assertGreater(len(passes), 100, post_rows[-3:])
        self.assertFalse(
            any("UNEXPECTED-PASS" in r for r in post_rows), post_rows[-3:]
        )
        trunc = [r for r in post_rows if r.startswith("TRUNC ")]
        self.assertEqual(len(trunc), 1, post_rows[-3:])
        self.assertIn("refused", trunc[0])
        total = [r for r in post_rows if r.startswith("total-calls=")]
        self.assertEqual(len(total), 1, post_rows[-3:])


_SYNTH_GEN = r"""
import java.io.ByteArrayOutputStream;
import java.io.DataOutputStream;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Emit the synthetic cold-scale corpus (raw bytes only). */
public final class Synth {
  static final class Asm {
    final ByteArrayOutputStream cpRaw = new ByteArrayOutputStream();
    final DataOutputStream cp = new DataOutputStream(cpRaw);
    int count;
    final Map<String, Integer> utf8 = new LinkedHashMap<>();

    int u(String s) {
      Integer hit = utf8.get(s);
      if (hit != null) return hit;
      try {
        cp.writeByte(1);
        cp.writeUTF(s);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      int idx = ++count;
      utf8.put(s, idx);
      return idx;
    }

    void nameDesc(String name, String desc) {
      int ni = u(name);
      int di = u(desc);
      try {
        cp.writeByte(12);
        cp.writeShort(ni);
        cp.writeShort(di);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      count++;
    }

    void methodType(String desc) {
      int di = u(desc);
      try {
        cp.writeByte(16);
        cp.writeShort(di);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      count++;
    }

    byte[] build(String internal, String superInternal, List<String[]> methods) {
      for (String[] md : methods) {
        u(md[0]);
        u(md[1]);
      }
      int selfUtf = u(internal);
      int superUtf = u(superInternal);
      int selfClass;
      int superClass;
      try {
        cp.writeByte(7);
        cp.writeShort(selfUtf);
        selfClass = ++count;
        cp.writeByte(7);
        cp.writeShort(superUtf);
        superClass = ++count;
        cp.flush();
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      DataOutputStream dos = new DataOutputStream(out);
      try {
        dos.writeInt(0xCAFEBABE);
        dos.writeShort(0);
        dos.writeShort(65);
        dos.writeShort(count + 1);
        dos.write(cpRaw.toByteArray());
        dos.writeShort(0x0021);
        dos.writeShort(selfClass);
        dos.writeShort(superClass);
        dos.writeShort(0); // interfaces_count
        dos.writeShort(0); // fields_count
        dos.writeShort(methods.size());
        for (String[] md : methods) {
          dos.writeShort(0x0001);
          dos.writeShort(u(md[0]));
          dos.writeShort(u(md[1]));
          dos.writeShort(0);
        }
        dos.writeShort(0);
        dos.flush();
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      return out.toByteArray();
    }
  }

  public static void main(String[] args) throws Exception {
    java.nio.file.Path corpus = java.nio.file.Path.of(args[0]);
    String fiber = "(Lghcjvm/rts/Fiber;)I";
    String boot =
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)"
            + "Ljava/lang/invoke/CallSite;";
    List<String> rows = new ArrayList<>();
    String[] groups = {"hs/ab/A", "hs/ab/B", "hs/ab/C"};
    int n = 0;
    for (String g : groups) {
      for (int m = 0; m < 40; m++) {
        String internal = g + "M" + m;
        Asm asm = new Asm();
        for (int i = 0; i < 150; i++) {
          asm.nameDesc("m" + i, fiber);
        }
        asm.nameDesc("lane", boot);
        asm.methodType(fiber);
        List<String[]> methods = new ArrayList<>();
        methods.add(new String[] {"<init>", "()V"});
        for (int i = 0; i < 150; i++) {
          methods.add(new String[] {"w" + i, fiber});
        }
        byte[] bytes = asm.build(internal, "ghcjvm/rts/Code", methods);
        String rel = internal.replace("/", "__") + ".class";
        java.nio.file.Files.write(corpus.resolve(rel), bytes);
        rows.add("[\"" + internal + "\", \"" + internal + "\", \"" + rel + "\"]");
        n++;
      }
    }
    StringBuilder sb = new StringBuilder("[");
    for (int i = 0; i < rows.size(); i++) {
      if (i > 0) sb.append(",");
      sb.append(rows.get(i));
    }
    System.out.println(sb.append("]").toString());
  }
}
"""


class LoaderOptRefusalTests(unittest.TestCase):
    def test_security_invariants_intact(self) -> None:
        for path, pin in INVARIANT_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_no_benchmark_tokens(self) -> None:
        for path in LANE_FILES:
            text = path.read_text(encoding="utf-8").lower()
            for token in FORBIDDEN_TOKENS:
                with self.subTest(file=path.name, token=token):
                    self.assertNotIn(token, text)

    def test_bench_sources_unmodified(self) -> None:
        for rel in BENCH_SOURCES:
            with self.subTest(source=rel):
                path = ROOT / rel
                self.assertTrue(path.is_file(), f"missing {rel}")
                proc = subprocess.run(
                    ["git", "status", "--porcelain", "--", rel],
                    capture_output=True, text=True, timeout=60,
                    cwd=str(ROOT),
                )
                self.assertEqual(proc.stdout.strip(), "",
                                 f"{rel} modified (INV-TEST-004)")


if __name__ == "__main__":
    unittest.main()

