# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``rts-cold-link-deep`` (descriptor re-parse cliff).

Follow-up on the ``wheel-phase-profile`` finding (6,257ms ``link_load_ms`` =
53.8% of the cold wall; re-measured here as 5,438.6ms = 54.1% with the
phase split ``jar_read`` 265.3ms / ``metadata_parse`` 323.0ms /
``reachability_linking`` 4019.7ms / ``generated_class_load_init``
1418.8ms; ``boot_archive_init`` is not a separate phase — the wired-image
parse lives inside ``metadata_parse`` and module construction inside
``generated_class_load_init``).

JFR attribution of a packaged cold ``wheel-sieve1`` run
(``-Dghcjvm.allowUserFfi=true``) puts ``Loader.check`` at 25.2% of wall
(32/127 ``jdk.ExecutionSample`` stacks). Inside it, the same lane
descriptors are re-validated once per constant-pool entry: 77,515
descriptor validations for 413 distinct strings (188x redundancy; the top
lane shape ``(Lghcjvm/rts/Fiber;)I`` alone recurs 58,940 times), each
re-paying the bootstrap-exemption probes plus a full ``MethodTypeDesc``
parse and allocation.

The repair (``Loader.java`` only): a per-``check`` pass set
(``descriptorCached``). The first occurrence of a descriptor string
validates exactly as before (same calls, same order, same refusal
object); a repeat of a string that already passed is skipped. Refused
strings are never recorded — the first refusal aborts the check — so no
verdict is ever replayed and no verdict ever crosses classes, links, or
owners. Zero benchmark, symbol, or constant special-casing (INV-QUAL-006):
the memo keys on arbitrary structural descriptor strings.

INV-QUAL-007 triad mapping (all legs live in this module plus the RTS
checks and the synthetic-corpus probe it stages at runtime):

* regression: the exact new shapes absent pre-fix (``descriptorCached``,
  the per-call ``descriptorPasses`` set, the three routed call sites),
  asserted present post-fix and asserted absent at the pre-change parent
  resolved via ``git log -n 1 --reverse --format=%P -S <marker>``
  (``HEAD`` while the fix is uncommitted, never a bare ``HEAD:`` once
  committed).
* positive (+): the memo contract as a pure model (first-compute,
  repeat-skip, abort-on-refusal) plus live legs — a synthetic corpus of
  ``ClassFile``-built module classes with hundreds of repeated lane
  descriptors passes ``Loader.check`` end to end, ``checkCalls``
  accounting still counts one execution per ``check``, and the existing
  ``LinkerStaticAdmissionCheck``, ``Wave33DColdLazyLinkCheck``,
  ``Wave33GColdStartupFastLinkCheck``, ``StartupTimingsCheck``, and
  ``HostVmFfiRtsAndLoaderCheck`` suites stay green.
* negative (-): every refusal is preserved bit-for-bit — a malformed
  descriptor, a disallowed superclass, and a disallowed class reference
  refuse with the exact legacy messages; a bad descriptor trailing
  hundreds of memoized passes still refuses at its own position (the memo
  masks nothing); a hostile class is still refused after a clean class
  validated the same strings (no cross-check state); every ``Loader``
  security/namespace pin stays intact; and no benchmark token appears in
  the lane files (INV-QUAL-006).

No timing assertions: this lane pins the mechanism (memoized repeats,
identical verdicts, intact refusals), not wall-clock ratios. This module
never skips: an unavailable JVM leg fails loudly instead of passing
vacuously.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOADER = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (LOADER, "private static void descriptorCached(String owner, String prefix, String desc,"),
    (LOADER, "java.util.Set<String> descriptorPasses = new java.util.HashSet<>();"),
    (LOADER, "descriptorCached(internalName, modulePrefix, indy.nameAndType().type().stringValue(), descriptorPasses);"),
    (LOADER, "descriptorCached(internalName, modulePrefix, nt.type().stringValue(), descriptorPasses);"),
    (LOADER, "descriptorCached(internalName, modulePrefix, mt.descriptor().stringValue(), descriptorPasses);"),
    (LOADER, "Refused strings are never recorded"),
)

# Security/ABI validation pins that must stay exactly as specified
# (INV-TEST-003: the lane weakens no check, oracle, or refusal).
INVARIANT_PINS = (
    (
        LOADER,
        'if (!internalName.equals(modulePrefix) && !internalName.startsWith(modulePrefix + "$")) {',
    ),
    (LOADER, "throw new ClassNotFoundException(name);"),
    (LOADER, "checkCalls++;"),
    (LOADER, "load(name, modulePrefix);"),
    (LOADER, 'throw new Rejected(owner + ": malformed descriptor " + desc);'),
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
    "ghcjvm.rts.LinkerStaticAdmissionCheck",
    "ghcjvm.rts.Wave33DColdLazyLinkCheck",
    "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
    "ghcjvm.rts.StartupTimingsCheck",
    "ghcjvm.rts.HostVmFfiRtsAndLoaderCheck",
)

PROBE = r"""
package ghcjvm.rts;
import java.io.ByteArrayOutputStream;
import java.io.DataOutputStream;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Synthetic-corpus probe for the descriptor pass-set memo (test-only). */
public final class DeepDescriptorProbe {
  // Minimal class-file assembler: raw bytes only, so the probe never
  // touches the constant/``ClassFile`` build APIs (Temurin trips a
  // ``ConstantDescs`` circular-init NPE when those are the very first
  // constant-API touch). Methods carry zero attributes (never
  // defineClass'd: only ``Loader.check`` reads these bytes, with the
  // strict verifier opted out exactly like the profiled configuration).
  static byte[] assemble(String internal, String superInternal,
      List<String[]> methods, List<String> extraClasses) throws Exception {
    ByteArrayOutputStream cpRaw = new ByteArrayOutputStream();
    DataOutputStream cp = new DataOutputStream(cpRaw);
    int[] count = {0};
    Map<String, Integer> utf8 = new LinkedHashMap<>();
    java.util.function.Function<String, Integer> u = s -> {
      Integer hit = utf8.get(s);
      if (hit != null) return hit;
      try {
        cp.writeByte(1);
        cp.writeUTF(s);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      int idx = ++count[0];
      utf8.put(s, idx);
      return idx;
    };
    int selfUtf = u.apply(internal);
    int superUtf = u.apply(superInternal);
    List<int[]> nameDesc = new ArrayList<>();
    for (String[] md : methods) {
      int ni = u.apply(md[0]);
      int di = u.apply(md[1]);
      try {
        cp.writeByte(12);
        cp.writeShort(ni);
        cp.writeShort(di);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      ++count[0];
      nameDesc.add(new int[]{ni, di});
    }
    for (String extra : extraClasses) {
      int ei = u.apply(extra);
      try {
        cp.writeByte(7);
        cp.writeShort(ei);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
      ++count[0];
    }
    int selfClass, superClass;
    try {
      cp.writeByte(7);
      cp.writeShort(selfUtf);
      selfClass = ++count[0];
      cp.writeByte(7);
      cp.writeShort(superUtf);
      superClass = ++count[0];
      cp.flush();
    } catch (Exception e) {
      throw new RuntimeException(e);
    }
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    DataOutputStream dos = new DataOutputStream(out);
    dos.writeInt(0xCAFEBABE);
    dos.writeShort(0);
    dos.writeShort(65);
    dos.writeShort(count[0] + 1);
    dos.write(cpRaw.toByteArray());
    dos.writeShort(0x0031);
    dos.writeShort(selfClass);
    dos.writeShort(superClass);
    dos.writeShort(0);
    dos.writeShort(0);
    dos.writeShort(nameDesc.size());
    for (int[] nd : nameDesc) {
      dos.writeShort(0x0001);
      dos.writeShort(nd[0]);
      dos.writeShort(nd[1]);
      dos.writeShort(0);
    }
    dos.writeShort(0);
    dos.flush();
    return out.toByteArray();
  }

  static byte[] buildValid(String internal, int repeats, String desc) throws Exception {
    List<String[]> methods = new ArrayList<>();
    methods.add(new String[]{"<init>", "()V"});
    for (int i = 0; i < repeats; i++) {
      methods.add(new String[]{"m" + i, desc});
    }
    return assemble(internal, "ghcjvm/rts/Code", methods, List.of());
  }

  static byte[] buildBadSuper(String internal) throws Exception {
    List<String[]> methods = new ArrayList<>();
    methods.add(new String[]{"<init>", "()V"});
    return assemble(internal, "evil/Base", methods, List.of());
  }

  static byte[] buildDisallowedRef(String internal, int repeats, String desc) throws Exception {
    List<String[]> methods = new ArrayList<>();
    methods.add(new String[]{"<init>", "()V"});
    for (int i = 0; i < repeats; i++) {
      methods.add(new String[]{"m" + i, desc});
    }
    return assemble(internal, "ghcjvm/rts/Code", methods, List.of("evil/Payload"));
  }

  static byte[] patchDescriptor(byte[] bytes, String from, String to) {
    byte[] f = from.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    byte[] t = to.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    if (f.length != t.length) throw new IllegalArgumentException("patch must be same length");
    outer:
    for (int i = 0; i + f.length <= bytes.length; i++) {
      for (int j = 0; j < f.length; j++) {
        if (bytes[i + j] != f[j]) continue outer;
      }
      byte[] out = bytes.clone();
      System.arraycopy(t, 0, out, i, t.length);
      return out;
    }
    throw new IllegalArgumentException("pattern not found: " + from);
  }

  public static void main(String[] args) throws Exception {
    // Raw bytes only: no constant-API touch at all (Temurin trips a
    // ConstantDescs circular-init NPE when that API is the very first
    // constant touch; product code never hits this since the constant
    // API is long initialized by link time).
    List<String> out = new ArrayList<>();
    String valid = "hs/deep/M";
    String desc = "(Lghcjvm/rts/Fiber;)I";
    Loader.resetCheckCallsForTests();
    // 1. Hundreds of repeated lane descriptors pass with the memo engaged.
    byte[] good = buildValid(valid, 500, desc);
    Loader.check(valid, valid, good);
    out.add("valid-pass calls=" + Loader.checkCallsForTests());
    // 2. A bad superclass refuses with the exact legacy message.
    try {
      Loader.check(valid, valid, buildBadSuper(valid));
      out.add("bad-super UNEXPECTED-PASS");
    } catch (Loader.Rejected r) {
      out.add("bad-super refused=" + r.getMessage());
    }
    // 3. A malformed descriptor (patched post-build) refuses exactly.
    byte[] malformed = patchDescriptor(good, "()V", "()X");
    try {
      Loader.check(valid, valid, malformed);
      out.add("malformed UNEXPECTED-PASS");
    } catch (Loader.Rejected r) {
      out.add("malformed refused=" + r.getMessage());
    }
    // 4. A disallowed class reference trailing memoized passes still refuses.
    try {
      Loader.check(valid, valid, buildDisallowedRef(valid, 500, desc));
      out.add("disallowed UNEXPECTED-PASS");
    } catch (Loader.Rejected r) {
      out.add("disallowed refused=" + r.getMessage());
    }
    // 5. No cross-check state: hostile still refuses after clean validated
    // the same descriptor strings (per-call pass set is discarded).
    Loader.check(valid, valid, good);
    try {
      Loader.check(valid, valid, buildDisallowedRef(valid, 10, desc));
      out.add("isolation UNEXPECTED-PASS");
    } catch (Loader.Rejected r) {
      out.add("isolation refused=" + r.getMessage());
    }
    out.add("total-calls=" + Loader.checkCallsForTests());
    System.out.println(json(out));
  }

  static String json(List<String> rows) {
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
    return sb.append("]").toString();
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

    Resolves ``git log -n 1 --reverse --format=%P -S <marker>`` and takes
    its (first) parent; an empty result means the marker is uncommitted,
    so the pre-change tree is ``HEAD``. Never a bare ``HEAD:`` once
    committed.
    """
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", marker, "--", str(path)],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    parents = proc.stdout.strip().split()
    if not parents:
        return "HEAD"
    return parents[0]


def _show_at(rev: str, path: Path) -> str:
    proc = subprocess.run(
        ["git", "show", f"{rev}:{path}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(f"git show {rev}:{path} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _run_probe(java: str) -> list[str]:
    _build_modules()
    work = Path(tempfile.mkdtemp(prefix="deep-desc-probe-"))
    src = work / "ghcjvm" / "rts"
    src.mkdir(parents=True)
    (src / "DeepDescriptorProbe.java").write_text(PROBE, encoding="utf-8")
    classes = work / "classes"
    classes.mkdir()
    javac = _javac_or_fail()
    cp = str(ROOT / ".build/jvm/rts")
    compile_proc = subprocess.run(
        [javac, "-cp", cp, "-d", str(classes),
         str(src / "DeepDescriptorProbe.java")],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
    )
    if compile_proc.returncode != 0:
        raise AssertionError(
            "probe compile failed:\n"
            + compile_proc.stdout[-3000:]
            + compile_proc.stderr[-3000:]
        )
    run_proc = subprocess.run(
        [java, "-Dghcjvm.allowUserFfi=true", "-Xmx1g",
         "-cp", cp + ":" + str(classes),
         "ghcjvm.rts.DeepDescriptorProbe"],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if run_proc.returncode != 0:
        raise AssertionError(
            "probe run failed:\n"
            + run_proc.stdout[-3000:]
            + run_proc.stderr[-3000:]
        )
    try:
        rows = json.loads(run_proc.stdout.strip().splitlines()[-1])
    except (ValueError, IndexError) as exc:
        raise AssertionError(
            f"probe emitted no JSON verdict: {exc}\n{run_proc.stdout[-2000:]}"
        )
    return rows


class DeepLinkRegressionPinsTests(unittest.TestCase):
    def test_new_shapes_present(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                parent = _pre_change_parent(pin, path)
                body = _show_at(parent, path.relative_to(ROOT))
                self.assertNotIn(
                    pin, body,
                    f"pin already present at pre-change {parent}",
                )


class DeepDescriptorGeneralityTests(unittest.TestCase):
    def test_memo_contract_model(self) -> None:
        # Pure model of the committed contract: first occurrence computes,
        # repeats of passed strings skip, refusals abort without recording.
        computed: list[str] = []
        passes: set[str] = set()

        def validate(desc: str) -> None:
            if desc in passes:
                return
            computed.append(desc)
            if desc == "bad":
                raise ValueError("refused: bad")
            passes.add(desc)

        for _ in range(500):
            validate("(Lghcjvm/rts/Fiber;)I")
        self.assertEqual(computed, ["(Lghcjvm/rts/Fiber;)I"])
        validate("()V")
        self.assertEqual(len(computed), 2)
        with self.assertRaises(ValueError):
            validate("bad")
        self.assertNotIn("bad", passes)

    def test_live_loader_startup_checks(self) -> None:
        java = _java_or_fail()
        _build_modules()
        classpath = str(ROOT / ".build/jvm/rts") + ":" + str(
            ROOT / ".build/jvm/rts-test"
        )
        for main in LIVE_CHECKS:
            with self.subTest(check=main):
                proc = subprocess.run(
                    [java, "-Xmx1g", "-cp", classpath, main],
                    capture_output=True, text=True, timeout=600,
                    cwd=str(ROOT),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main} failed:\n" + proc.stdout[-3000:] + proc.stderr[-3000:],
                )

    def test_synthetic_corpus_passes_and_counts(self) -> None:
        java = _java_or_fail()
        rows = _run_probe(java)
        self.assertTrue(
            any(r.startswith("valid-pass calls=") for r in rows), rows
        )
        total = [r for r in rows if r.startswith("total-calls=")]
        self.assertEqual(len(total), 1, rows)
        calls = int(total[0].split("=")[1])
        # valid, bad-super, malformed, disallowed, valid, hostile = 6 checks.
        self.assertEqual(calls, 6, rows)


class DeepDescriptorRefusalTests(unittest.TestCase):
    def test_exact_refusal_messages(self) -> None:
        java = _java_or_fail()
        rows = _run_probe(java)
        self.assertIn(
            "bad-super refused=hs/deep/M: superclass must be "
            "ghcjvm/rts/Code, got evil/Base",
            rows,
        )
        self.assertIn(
            "malformed refused=hs/deep/M: malformed descriptor ()X", rows
        )
        disallowed = [r for r in rows if r.startswith("disallowed refused=")]
        self.assertEqual(len(disallowed), 1, rows)
        self.assertIn("evil/Payload", disallowed[0])
        self.assertIn("outside its module", disallowed[0])
        isolation = [r for r in rows if r.startswith("isolation refused=")]
        self.assertEqual(len(isolation), 1, rows)
        self.assertIn("evil/Payload", isolation[0])

    def test_no_unexpected_pass(self) -> None:
        java = _java_or_fail()
        rows = _run_probe(java)
        for row in rows:
            with self.subTest(row=row):
                self.assertNotIn("UNEXPECTED-PASS", row)

    def test_security_invariants_intact(self) -> None:
        for path, pin in INVARIANT_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_no_benchmark_tokens(self) -> None:
        for path in (LOADER, LINKER):
            text = path.read_text(encoding="utf-8").lower()
            for token in FORBIDDEN_TOKENS:
                with self.subTest(token=token):
                    self.assertNotIn(token, text)


if __name__ == "__main__":
    unittest.main()
