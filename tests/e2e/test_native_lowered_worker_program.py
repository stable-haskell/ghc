#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native lowered-worker program acceptance: fixture JAR + receipt (leased).

Acceptance for the fresh `native-worker-program` fixture (Worker.applySucc
printed at 41, exact `42\\n`): the fixture compiles via the INSTALLED
`jvm-unknown-java25-ghc` command; ONLY the jar is copied elsewhere;
clean-environment deny-profile `java -jar` prints exactly `42\\n` with
empty stderr and exit 0; the jar carries the compiler-recorded
`META-INF/ghcjvm/entry.json` root identity (schema 1, io true,
declaring_module Main, exact GHC main Ident); a mutated non-worker-shaped
copy is refused loudly (nonzero rc, NO final jar).

Harness shape is exactly `test_source_to_jar_demo.py` legs 01/03c/04a
(reused read-only via module load): fresh work dirs outside the checkout,
exact-bytes fixture install, owned TMPDIR/HOME, procgroup children with
bounded timeouts, per-leg logs, no network.

Lane discipline ( parent correction, integration-owned bridge ):
this lane performs NO fresh frontend/GHC/javac/java execution. Static
legs (fixture bytes, gate-shape markers, committed-source presence,
pinned-GHC pin check, entry-record contract in source) run anywhere.
Behavior legs run ONLY in one integration leased batch, gated on
`GHC_JVM_NATIVE_WORKER_LEASED=1` plus the installed command; otherwise
they LOUD-SKIP (a skip is NOT acceptance). The Haskell-lowered T1
worker path itself (Gate/Lowerer/Encoder through the shared
Codegen/assembly bridge) stays integrator-owned: the behavior legs
consume it read-only, and the lowering-attribution leg demands a
bridge-emitted lowering receipt — absent the receipt it records
explicit BLOCKED-ON-SHARED naming the missing piece, never presenting
plain run output as lowered-path evidence. The Java `T1Program`
`println` composition is explicitly NOT acceptance here.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load_demo():
    spec = importlib.util.spec_from_file_location(
        "source_to_jar_demo_for_native_worker",
        ROOT / "tests" / "e2e" / "test_source_to_jar_demo.py",
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["source_to_jar_demo_for_native_worker"] = module
    spec.loader.exec_module(module)
    return module


demo = _load_demo()

FIXTURE = ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo" / "native-worker-program"

WORKER_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Worker (applySucc) where\n"
    "\n"
    "{-# NOINLINE applySucc #-}\n"
    "applySucc :: Int -> Int\n"
    "applySucc n = n + 1\n"
)
MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "import Worker (applySucc)\n"
    "\n"
    "main :: IO ()\n"
    "main = print (applySucc 41)\n"
)
WORKER_OUT = b"42\n"

# Non-worker-shaped mutant (gate "wrong-literal" class): must be refused.
MUTATED_WORKER_SRC = WORKER_SRC.replace("applySucc n = n + 1", "applySucc n = n + 2")

# Committed read-only bridge sources this lane consumes (never edits).
BRIDGE_SOURCES = [
    "native-hs/jstg-reader/GateCheck.hs",
    "native-hs/jstg-reader/Jstg/Gate.hs",
    "native-hs/jstg-reader/Jstg/Json.hs",
    "native-hs/jstg-lowerer/Lowerer.hs",
    "native-hs/worker-encoder/EncoderMain.hs",
    "native-hs/worker-encoder/T1Encoder.hs",
    "jvm/compiler/test/ghcjvm/compiler/ir/T1Program.java",
    "jvm/compiler/src/ghcjvm/compiler/ir/IrV0.java",
    "jvm/compiler/src/ghcjvm/compiler/ir/IrTransport.java",
    "jvm/compiler/src/ghcjvm/compiler/ir/IrBodyEmitter.java",
    "jvm/compiler/src/ghcjvm/compiler/EntryRecord.java",
    "jvm/rts/src/ghcjvm/rts/JarMain.java",
]
PINNED_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
PINNED_GHC_SHA256 = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"

EXPECTED_ENTRY = {
    "declaring_module": "Main",
    "entry": {
        "entity": "binding",
        "module": ":Main",
        "name": "main",
        "ns": "v",
        "unit": "main",
    },
    "io": True,
    "schema": 1,
}
ENTRY_PATH = "META-INF/ghcjvm/entry.json"

# Integrator-owned native-lowering attribution (strict, hash-bound).
#
# The assembled JAR must carry the receipt below; compile-log keyword
# vocabulary (Gate/Lowerer/T1/irv0/...) and bare filename presence are
# NEVER proof of lowering (they also match the old reference backend).
LOWERING_RECEIPT_PATH = "META-INF/ghcjvm/lowering-receipt.json"
# Bridge-recorded exact input JSTG doc bytes the receipt's jstg_sha256 binds.
LOWERING_JSTG_PATH = "META-INF/ghcjvm/jstg.json"

# The fixture's REAL qualified worker identity (never a guessed numbered name).
EXPECTED_WORKER = {
    "unit": "main",
    "module": "Worker",
    "name": "applySucc",
    "ns": "v",
}

# Exact receipt key set: no missing keys, no extra keys.
RECEIPT_KEYS = frozenset({
    "schema",
    "worker",
    "source_sha256",
    "jstg_sha256",
    "t1",
    "emitted_class",
    "class_sha256",
})

LEASE_VAR = "GHC_JVM_NATIVE_WORKER_LEASED"


def need_leased(test: unittest.TestCase) -> str:
    """Installed command AND explicit lease, else LOUD SKIP (not acceptance)."""
    if os.environ.get(LEASE_VAR) != "1":
        msg = (
            f"SKIP (NOT ACCEPTANCE): integration leased batch only "
            f"({LEASE_VAR}=1 unset); behavior + receipt legs are OWED"
        )
        print(f"[native-worker] {msg}", flush=True)
        test.skipTest(msg)
    return demo.need_cmd(test)


def read_entry(jar: Path) -> dict:
    with zipfile.ZipFile(jar) as zf:
        raw = zf.read(ENTRY_PATH)
    return json.loads(raw.decode("utf-8"))


class NativeWorkerStaticContract(unittest.TestCase):
    """Static legs: runnable in any lane, no toolchain execution."""

    maxDiff = 4096

    def test_00_fixture_bytes_exact(self) -> None:
        self.assertEqual((FIXTURE / "Worker.hs").read_text(encoding="utf-8"), WORKER_SRC)
        self.assertEqual((FIXTURE / "Main.hs").read_text(encoding="utf-8"), MAIN_SRC)
        readme = (FIXTURE / "README.md").read_text(encoding="utf-8")
        for marker in ("skip is not acceptance", "UNRUN",
                       "fresh originals",
                       "explicitly NOT", "BLOCKED-ON-SHARED"):
            self.assertIn(marker, readme, f"README missing honesty marker: {marker}")

    def test_01_gate_shape_markers(self) -> None:
        self.assertIn("{-# NOINLINE applySucc #-}", WORKER_SRC)
        self.assertIn("applySucc :: Int -> Int", WORKER_SRC)
        self.assertIn("applySucc n = n + 1", WORKER_SRC)
        self.assertIn("import Worker (applySucc)", MAIN_SRC)
        self.assertIn("print (applySucc 41)", MAIN_SRC)
        # The mutant really leaves the worker shape (wrong literal).
        self.assertIn("applySucc n = n + 2", MUTATED_WORKER_SRC)
        self.assertNotIn("n + 1", MUTATED_WORKER_SRC)

    def test_02_committed_bridge_sources_present(self) -> None:
        for rel in BRIDGE_SOURCES:
            path = ROOT / rel
            self.assertTrue(path.is_file(), f"committed bridge source absent: {rel}")
            first = path.read_text(encoding="utf-8").splitlines()[0]
            self.assertIn("SPDX-License-Identifier: Apache-2.0", first, rel)

    def test_03_pinned_ghc_pin(self) -> None:
        if not PINNED_GHC.is_file():
            msg = f"LOUD SKIP: pinned GHC absent: {PINNED_GHC}"
            print(f"[native-worker] {msg}", flush=True)
            self.skipTest(msg)
        digest = hashlib.sha256(PINNED_GHC.read_bytes()).hexdigest()
        self.assertEqual(digest, PINNED_GHC_SHA256, "REFUSED: pinned GHC sha mismatch")

    def test_04_entry_route_contract_in_source(self) -> None:
        record = (ROOT / "jvm/compiler/src/ghcjvm/compiler/EntryRecord.java").read_text(
            encoding="utf-8"
        )
        canonical = json.dumps(EXPECTED_ENTRY, sort_keys=True, separators=(",", ":"))
        self.assertIn(canonical, record,
                      "EntryRecord.java no longer documents the canonical entry bytes")
        jar_main = (ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java").read_text(
            encoding="utf-8"
        )
        self.assertIn(ENTRY_PATH, jar_main)


class NativeWorkerLeasedBatch(unittest.TestCase):
    """Behavior legs: ONE integration leased batch only (see module doc)."""

    maxDiff = 4096

    def test_10_control_hello(self) -> None:
        """Control: the installed command still builds/runs hello exactly."""
        cmd = need_leased(self)
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "nw-control-")
        tmp = demo.fresh_work(self, "nw-control-tmp-")
        home = demo.fresh_work(self, "nw-control-home-")
        demo.install_fixture(self, demo.FIXTURES / "hello" / "Main.hs",
                             work / "Main.hs", demo.HELLO_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=home)
        cpl = demo.run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                             demo.COMPILE_TIMEOUT, env)
        self.assertEqual(cpl.returncode, 0, f"control compile failed\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "nw-control-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = demo.run_child(self, logdir, "run",
                             [demo.resolve_java(), "-jar", "Main.jar"], elsewhere,
                             demo.RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, demo.HELLO_OUT, b""), f"log: {logdir}")

    def test_11_native_worker_jar_prints_42(self) -> None:
        """Acceptance: installed compile -> ONLY jar copied -> sandboxed
        `java -jar` prints exactly `42\\n`, empty stderr, rc 0, with the
        compiler-recorded entry identity and a jar receipt. Lowering
        attribution additionally requires the integrator-owned
        hash-bound lowering receipt; absent it the leg records
        BLOCKED-ON-SHARED, and a present-but-unbound receipt is
        refused (FAIL)."""
        cmd = need_leased(self)
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "nw-prog-")
        tmp = demo.fresh_work(self, "nw-prog-tmp-")
        home = demo.fresh_work(self, "nw-prog-home-")
        demo.install_fixture(self, FIXTURE / "Worker.hs", work / "Worker.hs", WORKER_SRC)
        demo.install_fixture(self, FIXTURE / "Main.hs", work / "Main.hs", MAIN_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=home)
        cpl = demo.run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                             demo.COMPILE_TIMEOUT, env)
        demo.retain_build(logdir, "compile", work / "Main.hs",
                          work / "Worker.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"native-worker compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        entry = read_entry(jar)
        self.assertEqual(entry, EXPECTED_ENTRY, f"entry.json={entry!r}\nlog: {logdir}")
        receipt = hashlib.sha256(jar.read_bytes()).hexdigest()
        (logdir / "jar-receipt.txt").write_text(
            f"sha256={receipt}\nentry={json.dumps(entry, sort_keys=True)}\n",
            encoding="utf-8",
        )
        elsewhere = demo.fresh_work(self, "nw-prog-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        run = demo.run_child(self, logdir, "run",
                             [demo.resolve_java(), "-jar", "Main.jar"], elsewhere,
                             demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, WORKER_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        # Stdout 42-equality above is an independent functional check only:
        # it cannot attribute lowering by itself. Attribution requires the
        # hash-bound lowering receipt; a present-but-unbound receipt is
        # refused (FAIL), never accepted on keywords or filename presence.
        worker_src_bytes = (work / "Worker.hs").read_bytes()
        try:
            validate_lowering_receipt(jar, worker_src_bytes)
        except LoweringReceiptMissing as exc:
            msg = f"BLOCKED-ON-SHARED: {exc}"
            print(f"[native-worker] {msg}", flush=True)
            self.skipTest(msg)

    def test_12_mutated_worker_refused(self) -> None:
        """Refusal: a non-worker-shaped copy (literal 2) is refused loudly —
        nonzero rc and NO final jar (never a jar printing 42)."""
        cmd = need_leased(self)
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "nw-mutant-")
        tmp = demo.fresh_work(self, "nw-mutant-tmp-")
        home = demo.fresh_work(self, "nw-mutant-home-")
        (work / "Worker.hs").write_text(MUTATED_WORKER_SRC, encoding="utf-8")
        demo.install_fixture(self, FIXTURE / "Main.hs", work / "Main.hs", MAIN_SRC)
        cpl = demo.run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                             demo.COMPILE_TIMEOUT,
                             demo.clean_env(tmpdir=tmp, homedir=home))
        demo.retain_build(logdir, "compile", work / "Main.hs",
                          work / "Worker.hs", work / "Main.jar")
        self.assertNotEqual(cpl.returncode, 0, "mutated worker must be refused")
        self.assertFalse((work / "Main.jar").exists(),
                         f"refused build left a FINAL jar\nlog: {logdir}")


class LoweringReceiptMissing(Exception):
    """The integrator-owned lowering receipt is absent from the JAR."""


def _is_sha256_hex(value: object) -> bool:
    return (
        isinstance(value, str)
        and len(value) == 64
        and all(c in "0123456789abcdef" for c in value)
    )


def validate_lowering_receipt(jar: Path, worker_src: bytes) -> None:
    """Strict native-lowering attribution for the fixture worker.

    Reads ``META-INF/ghcjvm/lowering-receipt.json`` from the assembled
    JAR and fully binds it. Returns None only when EVERY binding holds:

    * exact key set ``RECEIPT_KEYS`` with ``schema == 1``;
    * ``worker`` equals the fixture's real qualified identity (unit
      ``main``, module ``Worker``, name ``applySucc``, ns ``v``);
    * ``source_sha256`` equals the sha256 of the exact compiled
      ``Worker.hs`` bytes;
    * ``jstg_sha256`` equals the sha256 of the bridge-recorded input
      JSTG doc bytes (``META-INF/ghcjvm/jstg.json`` in the same JAR);
    * ``t1`` is the exact transported IR text (non-empty string);
    * ``class_sha256`` equals the sha256 of the ``emitted_class``
      entry's bytes in the same JAR.

    Raises ``LoweringReceiptMissing`` when the receipt resource is
    absent (the caller records BLOCKED-ON-SHARED loud skip, never a
    pass). Raises ``AssertionError`` (leg refusal, i.e. FAIL) on ANY
    mismatch: malformed JSON, missing/extra keys, worker-identity
    inequality, malformed hash fields, or any hash inequality.
    Compile-log keyword vocabulary and bare filename existence are
    never consulted and never count as proof.
    """
    try:
        with zipfile.ZipFile(jar) as zf:
            names = set(zf.namelist())
            if LOWERING_RECEIPT_PATH not in names:
                raise LoweringReceiptMissing(
                    "integrator-owned native-worker lowering receipt absent "
                    f"({LOWERING_RECEIPT_PATH} not in the assembled jar); "
                    "run output alone is not lowered-path evidence"
                )
            raw = zf.read(LOWERING_RECEIPT_PATH)
    except LoweringReceiptMissing:
        raise
    except Exception as exc:
        raise AssertionError(
            f"REFUSED: cannot inspect assembled jar {jar}: {exc}"
        ) from exc
    try:
        receipt = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} is not valid UTF-8 JSON: {exc}"
        ) from exc
    if not isinstance(receipt, dict):
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} must be a JSON object"
        )
    keys = set(receipt.keys())
    if keys != set(RECEIPT_KEYS):
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} keys={sorted(keys)} "
            f"want exactly {sorted(RECEIPT_KEYS)}"
        )
    if type(receipt["schema"]) is not int or receipt["schema"] != 1:
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} schema={receipt['schema']!r} want 1"
        )
    if receipt["worker"] != EXPECTED_WORKER:
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} worker={receipt['worker']!r} "
            f"want {EXPECTED_WORKER!r}"
        )
    for field in ("source_sha256", "jstg_sha256", "class_sha256"):
        if not _is_sha256_hex(receipt[field]):
            raise AssertionError(
                f"REFUSED: {LOWERING_RECEIPT_PATH} {field} "
                f"is not sha256 hex: {receipt[field]!r}"
            )
    if not isinstance(receipt["t1"], str) or not receipt["t1"].strip():
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} t1 must be non-empty IR text"
        )
    if not isinstance(receipt["emitted_class"], str) or not receipt["emitted_class"]:
        raise AssertionError(
            f"REFUSED: {LOWERING_RECEIPT_PATH} emitted_class must name a jar entry"
        )
    actual_source = hashlib.sha256(worker_src).hexdigest()
    if actual_source != receipt["source_sha256"]:
        raise AssertionError(
            f"REFUSED: source_sha256 mismatch: receipt={receipt['source_sha256']} "
            f"recomputed={actual_source} over the exact compiled Worker.hs bytes"
        )
    try:
        with zipfile.ZipFile(jar) as zf:
            names = set(zf.namelist())
            if LOWERING_JSTG_PATH not in names:
                raise AssertionError(
                    f"REFUSED: {LOWERING_JSTG_PATH} absent: "
                    "the jstg_sha256 binding is unverifiable"
                )
            jstg_bytes = zf.read(LOWERING_JSTG_PATH)
            if receipt["emitted_class"] not in names:
                raise AssertionError(
                    f"REFUSED: emitted_class {receipt['emitted_class']!r} "
                    "absent from the assembled jar"
                )
            class_bytes = zf.read(receipt["emitted_class"])
    except AssertionError:
        raise
    except Exception as exc:
        raise AssertionError(
            f"REFUSED: cannot read bound entries from {jar}: {exc}"
        ) from exc
    actual_jstg = hashlib.sha256(jstg_bytes).hexdigest()
    if actual_jstg != receipt["jstg_sha256"]:
        raise AssertionError(
            f"REFUSED: jstg_sha256 mismatch: receipt={receipt['jstg_sha256']} "
            f"recomputed={actual_jstg} over {LOWERING_JSTG_PATH} bytes"
        )
    actual_class = hashlib.sha256(class_bytes).hexdigest()
    if actual_class != receipt["class_sha256"]:
        raise AssertionError(
            f"REFUSED: class_sha256 mismatch: receipt={receipt['class_sha256']} "
            f"recomputed={actual_class} over {receipt['emitted_class']} bytes"
        )


if __name__ == "__main__":
    unittest.main(verbosity=2)
