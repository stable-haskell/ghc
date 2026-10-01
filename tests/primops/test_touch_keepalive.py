# SPDX-License-Identifier: Apache-2.0
"""TOUCH-TT-2 behavioural keep-alive: lowered touch# loads its argument and calls the fence helper.

Compiles the committed ``touch-O0``/``touch-O1`` JSTG fixtures with the
real compiler (``ghcjvm.compiler.Main``) and disassembles every emitted
class with ``javap -c``. At least one method must contain the keep-alive
sequence point, in order: an ``aload`` of the argument slot, then
``invokestatic ghcjvm/rts/Thunk.touch (Ljava/lang/Object;)V``
(the fence-helper call edge the TouchFamily emitter lowers touch# to;
TOUCH-TT-1 retargeted it from the ``isLinkHolder`` predicate to the
``reachabilityFence`` helper, which returns void, so no ``pop``
follows). The reference is therefore live on the operand stack and in
the callee parameter at that program point, in order -- the JVM
counterpart of native touch# (no code, ReadWriteEffect keeps the call
ordered). The input fixture must still name ``touch#`` or the test
fails rather than passing vacuously.

This is the behavioural kill for the single-hunk emitter mutant
``fixtures/mutants/touch-noop-keepalive.patch`` (the emitter body is
replaced with nothing, so touch# lowers to no bytecode): under the
mutant no method references the fence helper and both tests fail.
Replay with ``patch -p1`` in a scratch export, rebuild the jars,
rerun. The mutant lives beside this test, not under
``conformance/mutants/``: no value printed by a conformance twin can
observe liveness, so the check-jvm runner could never report DIFFERENT
for it and ``make ready`` would go red (NULLADDR/PLUSADDR precedent).

TT1-2/TT2-1 slot tie: ``test_emitter_loads_own_argument_slot`` runs
the touch# emitter directly (``fixtures/TouchSlotProbe.java``) with
non-identity slot arrays (first argument slot 7, never 0) and requires
every fence call to be immediately preceded by ``aload 7`` -- the
emitter's OWN argument slot, not any aload. This is the behavioural
kill for the single-hunk mutant
``fixtures/mutants/touch-wrong-slot.patch`` (``cb.aload(a[0])`` replaced
with ``cb.aload(0)``); the s2b emitter golden (non-identity since
TT-2b) kills it independently. Replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun.

Subsumes the retired MemCheck pins: ``touch-edge-linkage`` (the exact
(Object)V static target is asserted in emitted code, and
test_touch_exec proves it resolves at run time),
``touch-edge-keeps-alive``/``-pressure`` (those collected before the
edge and rooted the object via witness.get, so they passed with or
without it; the emitted sequence point is the only deterministic
observable of the mechanism short of TT-1's reachabilityFence), and the
``touch-edge-*-identity`` carrier pins (end-to-end value preservation
through the real touch# call shape is proven by test_touch_exec and the
TouchBarrier/TouchChain twins).
"""

from __future__ import annotations

import hashlib
import os
import re
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = Path(__file__).resolve().parent / "fixtures"
SLOT_PROBE = FIXTURES / "TouchSlotProbe.java"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"

_INSN_RE = re.compile(r"^\s*(\d+):\s+(\S+)(.*)$")
_FENCE = "Thunk.touch:(Ljava/lang/Object;)V"
# First touch# argument slot used by TouchSlotProbe; never 0, so a
# hardcoded aload_0 diverges instead of colliding (TT1-2/TT2-1).
_OWN_SLOT = 7


def _tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / name) if home else name


def _java() -> str:
    return _tool("java")


def _javap() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "javap") if home else "javap"


def _jar_inputs_digest() -> str | None:
    """sha256 over the sorted jar-input paths and contents (B5A-3).

    Covers exactly the derivation inputs of the two jars (``jvm/rts/src``
    and ``jvm/compiler/src``). Returns None on any read error so the
    caller fails closed to a rebuild.
    """
    try:
        digest = hashlib.sha256()
        for root in ("jvm/rts/src", "jvm/compiler/src"):
            src_root = ROOT / root
            if not src_root.is_dir():
                return None
            entries = sorted(
                (path.relative_to(ROOT).as_posix(), path)
                for path in src_root.rglob("*")
                if not path.is_dir()
            )
            for rel, path in entries:
                digest.update(rel.encode("utf-8"))
                digest.update(b"\0")
                digest.update(path.read_bytes())
                digest.update(b"\0")
    except OSError:
        return None
    return digest.hexdigest()


def _jars_fresh() -> bool:
    """True only if both jars exist and match the recorded input digest.

    Existence alone is not enough: a source edit (or mutant) made after
    the jar build must force a rebuild, otherwise tests pass on stale
    bytecode (B5A-3). Fail-closed: missing jars, a missing/corrupt
    stamp, a digest mismatch, or any read error reports stale.
    """
    if not (RTS_JAR.is_file() and COMPILER_JAR.is_file()):
        return False
    try:
        recorded = (
            (ROOT / ".build" / "jvm" / ".jar-inputs.sha256").read_text(encoding="utf-8").split()
        )
    except OSError:
        return False
    if not recorded:
        return False
    current = _jar_inputs_digest()
    return current is not None and recorded[0] == current


def _ensure_jars() -> None:
    if _jars_fresh():
        return
    r = subprocess.run(
        ["make", "--no-print-directory", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(f"make jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}")
    digest = _jar_inputs_digest()
    if digest is None:
        return
    stamp = ROOT / ".build" / "jvm" / ".jar-inputs.sha256"
    stamp.parent.mkdir(parents=True, exist_ok=True)
    tmp = stamp.with_name(".jar-inputs.sha256.tmp")
    tmp.write_text(digest + "\n", encoding="utf-8")
    os.replace(tmp, stamp)


def _disassemble(level: str) -> str:
    """Compile the touch fixture and return javap -c of every emitted class."""
    fixture = FIXTURES / f"touch-{level}.jstg.json"
    text = fixture.read_text(encoding="utf-8")
    if "touch#" not in text:
        raise AssertionError(
            f"fixture {fixture.name} names no touch#; test would be vacuous"
        )
    with tempfile.TemporaryDirectory(prefix="touch-keepalive-") as td:
        jar = Path(td) / "out.jar"
        proc = subprocess.run(
            [_java(), "-Xmx1g", "-cp",
             os.pathsep.join((str(COMPILER_JAR), str(RTS_JAR))),
             "ghcjvm.compiler.Main", "--jar", str(jar), str(fixture)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"compiler Main exit {proc.returncode} for {fixture.name}:\n"
                f"{proc.stderr[-2000:]}"
            )
        if not jar.is_file():
            raise AssertionError(f"compiler produced no jar for {fixture.name}")
        with zipfile.ZipFile(jar) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]
        if not classes:
            raise AssertionError(f"jar for {fixture.name} has no classes")
        parts = []
        for entry in classes:
            dotted = entry[: -len(".class")].replace("/", ".")
            jp = subprocess.run(
                [_javap(), "-c", "-p", "-cp", str(jar), dotted],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=120,
            )
            if jp.returncode != 0:
                raise AssertionError(
                    f"javap -c {dotted} exit {jp.returncode}:\n{jp.stderr[-2000:]}"
                )
            parts.append(f"// class {dotted}\n{jp.stdout}")
        return "\n".join(parts)


def _edge_hits(dis: str) -> tuple[int, int]:
    """Return (fence calls, full aload/invoke pairs) in disassembly.

    The fence helper returns void (TOUCH-TT-1), so no pop follows the
    call; the pair asserts the argument slot is loaded immediately
    before it.
    """
    insns: list[tuple[str, str]] = []
    for line in dis.splitlines():
        m = _INSN_RE.match(line)
        if m:
            insns.append((m.group(2), m.group(3)))
    calls = sum(
        1 for mn, rest in insns if mn == "invokestatic" and _FENCE in rest
    )
    pairs = 0
    for i, (mn, rest) in enumerate(insns):
        if mn != "invokestatic" or _FENCE not in rest:
            continue
        prev_ok = i > 0 and insns[i - 1][0].startswith("aload")
        if prev_ok:
            pairs += 1
    return calls, pairs


def _aload_slot(mnemonic: str, rest: str) -> int | None:
    """Local slot loaded by an aload insn, or None when not an aload."""
    if mnemonic == "aload":
        try:
            return int(rest.strip().split()[0])
        except (ValueError, IndexError):
            return None
    if mnemonic.startswith("aload_"):
        try:
            return int(mnemonic[len("aload_"):])
        except ValueError:
            return None
    return None


def _emit_slot_disassembly() -> str:
    """Run the touch# emitter on non-identity slots; return javap -c output."""
    with tempfile.TemporaryDirectory(prefix="touch-slot-") as td:
        work = Path(td)
        classes = work / "classes"
        classes.mkdir()
        jc = subprocess.run(
            [_tool("javac"), "--release", "25",
             "-cp", os.pathsep.join((str(COMPILER_JAR), str(RTS_JAR))),
             "-d", str(classes), str(SLOT_PROBE)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )
        if jc.returncode != 0:
            raise AssertionError(
                "TouchSlotProbe javac failed:\n" + jc.stderr[-2000:]
            )
        target = work / "TouchSlot.class"
        run = subprocess.run(
            [_java(), "-cp",
             os.pathsep.join((str(classes), str(COMPILER_JAR), str(RTS_JAR))),
             "TouchSlotProbe", str(target)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )
        if run.returncode != 0 or not target.is_file():
            raise AssertionError(
                f"TouchSlotProbe exit {run.returncode}:\n"
                f"{run.stderr[-2000:]}"
            )
        if "ARGSLOTS:1 RESULT-SLOTS:0" not in run.stdout:
            raise AssertionError(
                "touch# Spec shape drifted; slot tie would be vacuous:\n"
                + run.stdout[-1000:]
            )
        jp = subprocess.run(
            [_javap(), "-c", "-p", "-cp", str(work), "TouchSlot"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        if jp.returncode != 0:
            raise AssertionError(
                f"javap -c TouchSlot exit {jp.returncode}:\n{jp.stderr[-2000:]}"
            )
        return jp.stdout


def _own_slot_hits(dis: str) -> tuple[int, int, list[int | None]]:
    """Return (fence calls, aload-7/fence pairs, all slots loaded at calls)."""
    insns: list[tuple[str, str]] = []
    for line in dis.splitlines():
        m = _INSN_RE.match(line)
        if m:
            insns.append((m.group(2), m.group(3)))
    calls = 0
    pairs = 0
    slots: list[int | None] = []
    for i, (mn, rest) in enumerate(insns):
        if mn != "invokestatic" or _FENCE not in rest:
            continue
        calls += 1
        slot = _aload_slot(*insns[i - 1]) if i > 0 else None
        slots.append(slot)
        if slot == _OWN_SLOT:
            pairs += 1
    return calls, pairs, slots


class TouchKeepAlive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def _check_level(self, level: str) -> None:
        dis = _disassemble(level)
        calls, pairs = _edge_hits(dis)
        self.assertGreaterEqual(
            calls, 1,
            f"{level}: no invokestatic to {_FENCE} in lowered code "
            f"(touch# keeps nothing alive):\n{dis[:4000]}",
        )
        self.assertGreaterEqual(
            pairs, 1,
            f"{level}: fence call present {calls}x but never as the "
            f"aload/invokestatic sequence point:\n{dis[:4000]}",
        )

    def test_O0_emits_keepalive_edge(self) -> None:
        self._check_level("O0")

    def test_O1_emits_keepalive_edge(self) -> None:
        self._check_level("O1")

    def test_emitter_loads_own_argument_slot(self) -> None:
        dis = _emit_slot_disassembly()
        calls, pairs, slots = _own_slot_hits(dis)
        self.assertGreaterEqual(
            calls, 1,
            f"no invokestatic to {_FENCE} in emitter output:\n{dis[:4000]}",
        )
        self.assertEqual(
            pairs, calls,
            f"fence call loads slot(s) {slots}, not the emitter's own "
            f"argument slot {_OWN_SLOT} every time:\n{dis[:4000]}",
        )


if __name__ == "__main__":
    unittest.main()
