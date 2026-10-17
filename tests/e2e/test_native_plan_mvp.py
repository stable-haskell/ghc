#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native plan-MVP acceptance: two-Int branch worker fixture (Haskell lane).

Acceptance for the fresh `native-plan-mvp` fixture (single `Main.hs`
defining its own `NOINLINE` two-`Int` worker `planWorker` with a real
branch and several primops): once the parent wires the plan route, the
fixture compiles via the INSTALLED `jvm-unknown-java25-ghc` command
with the explicit plan-route spelling; ONLY the jar is copied
elsewhere; clean-environment deny-profile `java -jar` prints the exact
recorded oracle bytes with empty stderr and exit 0; the jar carries
the decoupled protocol receipt
`META-INF/ghcjvm/method-plan-receipt.json` (6 keys, NO `t1` field)
hash-binding the embedded `META-INF/ghcjvm/method-plan.json` bytes,
the compiled source bytes, and the emitted class bytes.

Contract is docs/adr/0026-whole-method-plan-v1.md (ADOPTED) plus the
plan section of goals/0029-minimal-jdk-haskell-backend.md: exact
wire-shape table (no extra keys), `(Fiber)I` ABI with reserved slots
0/1, definite-init label states, forward DAG, decoupled protocol
receipt, legacy T1 + frozen 7-key receipt untouched.

Harness shape is exactly `test_source_to_jar_demo.py` legs 01/03c/04a
(reused read-only via module load): fresh work dirs outside the
checkout, exact-bytes fixture install, owned TMPDIR/HOME, procgroup
children with bounded timeouts, per-leg logs, no network.

Lane discipline (Haskell accept fixture/tests only): this lane owns
ONLY `tests/e2e/fixtures/source-to-jar-demo/native-plan-mvp/` and
this file. It performs NO frontend/GHC/javac/java execution except
the pinned-oracle interpreted runs already recorded as constants
(see README). Static legs (fixture bytes, gate markers, recorded
worker identity, oracle bytes, wire-contract constants against the
committed ADR text, legacy-lane tripwire, and validator
accept/refuse vectors over synthetic in-test jars) run anywhere.
Behavior legs run ONLY in one integration leased batch, gated on
`GHC_JVM_NATIVE_PLAN_LEASED=1` plus the installed command plus the
explicit plan-route spelling in `GHC_JVM_PLAN_ROUTE`; otherwise they
LOUD-SKIP (a skip is NOT acceptance). The exact installed-command
flag spelling for the plan route is parent-owned and unwired: this
file never invents one (it shlex-splits `GHC_JVM_PLAN_ROUTE` and
refuses to proceed when it is absent). Anything else ambiguous
likewise refuses in code and is listed in the file's UNRESOLVED
note, never guessed.

UNRESOLVED (owned by the integrator/parent, not this lane):
  U1  exact installed-command plan-route flag spelling (await
      `GHC_JVM_PLAN_ROUTE`; behavior legs skip until set).
  U2  exact `method.owner` code-class naming the wired encoder will
      emit (receipt validation binds `emitted_class` bytes by hash
      and never hardcodes the class name).
  U3  whether the wired admission refuses shape-changed mutant
      sources at compile time or compiles them under a fresh
      binding (test_12 accepts either; only accepting a mutant AS
      the original bytes is a refusal failure).

The legacy single-source `+1` lane (`native-worker-single`,
`test_native_lowered_worker_program.py`, frozen 7-key
`lowering-receipt.json`) is preserved untouched; a static tripwire
leg below fails if its contract markers move.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shlex
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load_demo():
    spec = importlib.util.spec_from_file_location(
        "source_to_jar_demo_for_native_plan",
        ROOT / "tests" / "e2e" / "test_source_to_jar_demo.py",
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["source_to_jar_demo_for_native_plan"] = module
    spec.loader.exec_module(module)
    return module


demo = _load_demo()

FIXTURE = (
    ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo" / "native-plan-mvp"
)

MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "{-# NOINLINE planWorker #-}\n"
    "planWorker :: Int -> Int -> Int\n"
    "planWorker x y = if x < y then x * 3 - y else (x + y) * 2\n"
    "\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print (planWorker 3 10)\n"
    "  print (planWorker 10 3)\n"
    "  print (planWorker maxBound 2)\n"
    "  print (planWorker minBound (-5))\n"
)

# Recorded from the pinned-oracle (`ghc-jvm-native-oracle-9.14`,
# store `yvg3dxx4…`) INTERPRETED run (`ghc --run Main.hs`) of the
# committed bytes: taken branch -1, fall-through 26, overflow wrap 2,
# negative branch leg minBound+5. Behavior evidence for the Haskell
# source only, never plan-route evidence.
EXPECTED_OUT = b"-1\n26\n2\n-9223372036854775803\n"

# Recorded from the real pinned-GHC `-O1 -ddump-stg` export of the
# committed bytes (`$wplanWorker = \\r [ww ww1] / case <# …`,
# `*#`/`-#`/`+#` bodies, reentrant wrapper `planWorker` only
# boxes): raw workers are `$w`-prefixed, never the source-level
# name; this value was observed, never guessed.
EXPECTED_WORKER_PLAN = {
    "unit": "main",
    "module": "Main",
    "name": "$wplanWorker",
    "ns": "v",
}

# Shape-changed mutants (binding changes, worker shape retained):
# literal mutant (`x * 3` -> `x * 4`, "wrong-literal" class) and
# branch-swap mutant (`x < y` -> `x > y`). Oracle outputs recorded
# from pinned interpreted runs of the exact mutant bytes; a mutant
# jar must NEVER be accepted as the original bytes (see test_12).
MUTANT_LITERAL_SRC = MAIN_SRC.replace("x * 3 - y", "x * 4 - y")
MUTANT_LITERAL_OUT = b"2\n26\n2\n5\n"
MUTANT_BRANCH_SRC = MAIN_SRC.replace("if x < y", "if x > y")
MUTANT_BRANCH_OUT = b"26\n27\n9223372036854775803\n-10\n"

# Wire-contract constants (ADR 0026, exact — no extra keys anywhere).
PLAN_RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json"
PLAN_PATH = "META-INF/ghcjvm/method-plan.json"
PLAN_RECEIPT_KEYS = frozenset({
    "plan_receipt_schema",
    "worker",
    "source_sha256",
    "plan_sha256",
    "emitted_class",
    "class_sha256",
})
PLAN_DESCRIPTOR = "(Lghcjvm/rts/Fiber;)I"
PLAN_PROFILE = "mplan-blockInt-v1"
PLAN_GATE = "native-plan-v1"
PLAN_LIMITS = {"max_slots": 16, "max_instructions": 64, "max_labels": 16}
PLAN_ADMISSION_KEYS = frozenset({"worker", "doc_sha256", "source_sha256", "gate"})
PLAN_RESERVED = [
    {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
    {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
]

ADR = ROOT / "docs" / "adr" / "0026-whole-method-plan-v1.md"
GOAL29 = ROOT / "goals" / "0029-minimal-jdk-haskell-backend.md"

# Legacy +1 lane tripwire: the frozen 7-key receipt and the recorded
# single-source worker identity must still read exactly so.
LEGACY_TEST = ROOT / "tests" / "e2e" / "test_native_lowered_worker_program.py"
LEGACY_RECEIPT_KEYS = (
    '"schema"',
    '"worker"',
    '"source_sha256"',
    '"jstg_sha256"',
    '"t1"',
    '"emitted_class"',
    '"class_sha256"',
)
LEGACY_SINGLE = (
    ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo" / "native-worker-single"
)

PINNED_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
PINNED_GHC_SHA256 = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"

LEASE_VAR = "GHC_JVM_NATIVE_PLAN_LEASED"
PLAN_ROUTE_VAR = "GHC_JVM_PLAN_ROUTE"


def need_leased(test: unittest.TestCase) -> str:
    """Installed command AND explicit lease, else LOUD SKIP (not acceptance)."""
    if os.environ.get(LEASE_VAR) != "1":
        msg = (
            f"SKIP (NOT ACCEPTANCE): integration leased batch only "
            f"({LEASE_VAR}=1 unset); behavior + receipt legs are OWED"
        )
        print(f"[native-plan] {msg}", flush=True)
        test.skipTest(msg)
    return demo.need_cmd(test)


def need_plan_route(test: unittest.TestCase) -> list[str]:
    """Exact parent-wired plan-route argv, else LOUD SKIP (never guessed)."""
    raw = os.environ.get(PLAN_ROUTE_VAR)
    if not raw or not raw.strip():
        msg = (
            f"SKIP (NOT ACCEPTANCE): {PLAN_ROUTE_VAR} unset; the parent "
            "has not wired the exact installed-command plan-route "
            "spelling, and this lane never invents flags (see U1)"
        )
        print(f"[native-plan] {msg}", flush=True)
        test.skipTest(msg)
    return shlex.split(raw)


class PlanReceiptMissing(Exception):
    """The integrator-owned protocol receipt is absent from the JAR."""


def _is_sha256_hex(value: object) -> bool:
    return (
        isinstance(value, str)
        and len(value) == 64
        and all(c in "0123456789abcdef" for c in value)
    )


def validate_plan_receipt(jar: Path, source_bytes: bytes) -> dict:
    """Strict plan-route attribution for the fixture worker.

    Reads ``META-INF/ghcjvm/method-plan-receipt.json`` from the
    assembled JAR and fully binds it. Returns the receipt only when
    EVERY binding holds:

    * exact key set ``PLAN_RECEIPT_KEYS`` (decoupled: NO ``t1``
      field) with ``plan_receipt_schema == 1``;
    * ``worker`` equals the recorded real identity
      (``EXPECTED_WORKER_PLAN``);
    * ``source_sha256`` equals the sha256 of the exact compiled
      source bytes;
    * ``plan_sha256`` equals the sha256 of the embedded plan bytes
      (``META-INF/ghcjvm/method-plan.json`` in the same JAR);
    * ``class_sha256`` equals the sha256 of the ``emitted_class``
      entry's bytes in the same JAR (the class NAME is bound by
      the hash, never hardcoded here — see U2).

    Raises ``PlanReceiptMissing`` when the receipt resource is
    absent (the caller records BLOCKED-ON-SHARED loud skip, never a
    pass). Raises ``AssertionError`` (leg refusal, i.e. FAIL) on ANY
    mismatch: malformed JSON, missing/extra keys, worker-identity
    inequality, malformed hash fields, missing plan/class entries,
    or any hash inequality.
    """
    with zipfile.ZipFile(jar) as zf:
        names = set(zf.namelist())
        if PLAN_RECEIPT_PATH not in names:
            raise PlanReceiptMissing(
                "integrator-owned plan protocol receipt absent "
                f"({PLAN_RECEIPT_PATH} not in the assembled jar); "
                "run output alone is not plan-route evidence"
            )
        try:
            receipt = json.loads(zf.read(PLAN_RECEIPT_PATH).decode("utf-8"))
        except (ValueError, UnicodeDecodeError) as exc:
            raise AssertionError(f"REFUSED: plan receipt malformed: {exc}")
        if not isinstance(receipt, dict):
            raise AssertionError("REFUSED: plan receipt is not an object")
        if set(receipt.keys()) != set(PLAN_RECEIPT_KEYS):
            raise AssertionError(
                "REFUSED: plan receipt keys "
                f"{sorted(receipt.keys())} != {sorted(PLAN_RECEIPT_KEYS)}"
            )
        if receipt["plan_receipt_schema"] != 1:
            raise AssertionError("REFUSED: plan_receipt_schema != 1")
        if receipt["worker"] != EXPECTED_WORKER_PLAN:
            raise AssertionError(
                f"REFUSED: worker {receipt['worker']!r} != recorded identity"
            )
        for key in ("source_sha256", "plan_sha256", "class_sha256"):
            if not _is_sha256_hex(receipt[key]):
                raise AssertionError(f"REFUSED: {key} not sha256 hex")
        if receipt["source_sha256"] != hashlib.sha256(source_bytes).hexdigest():
            raise AssertionError("REFUSED: source_sha256 != compiled source bytes")
        if PLAN_PATH not in names:
            raise AssertionError(f"REFUSED: embedded plan absent ({PLAN_PATH})")
        plan_bytes = zf.read(PLAN_PATH)
        if receipt["plan_sha256"] != hashlib.sha256(plan_bytes).hexdigest():
            raise AssertionError("REFUSED: plan_sha256 != embedded plan bytes")
        emitted = receipt["emitted_class"]
        if not isinstance(emitted, str) or not emitted or emitted not in names:
            raise AssertionError(
                f"REFUSED: emitted_class {emitted!r} not a jar entry"
            )
        class_bytes = zf.read(emitted)
        if receipt["class_sha256"] != hashlib.sha256(class_bytes).hexdigest():
            raise AssertionError("REFUSED: class_sha256 != emitted class bytes")
    return receipt


def _synthetic_jar(
    tmp: Path,
    *,
    plan_bytes: bytes = b'{"plan_schema":1}',
    class_bytes: bytes = b"\xca\xfe\xba\xbe",
    receipt: dict | None = None,
    with_receipt: bool = True,
    with_plan: bool = True,
) -> Path:
    """Build an in-test jar binding (or misbinding) plan receipt fields."""
    source_bytes = MAIN_SRC.encode("utf-8")
    plan_digest = hashlib.sha256(plan_bytes).hexdigest()
    class_digest = hashlib.sha256(class_bytes).hexdigest()
    if receipt is None:
        receipt = {
            "plan_receipt_schema": 1,
            "worker": dict(EXPECTED_WORKER_PLAN),
            "source_sha256": hashlib.sha256(source_bytes).hexdigest(),
            "plan_sha256": plan_digest,
            "emitted_class": "hs/Main.class",
            "class_sha256": class_digest,
        }
    jar = tmp / "synthetic.jar"
    with zipfile.ZipFile(jar, "w") as zf:
        if with_receipt:
            zf.writestr(PLAN_RECEIPT_PATH, json.dumps(receipt, sort_keys=True))
        if with_plan:
            zf.writestr(PLAN_PATH, plan_bytes)
        zf.writestr("hs/Main.class", class_bytes)
    return jar


class NativePlanStaticContract(unittest.TestCase):
    """Static legs: runnable in any lane, no toolchain execution."""

    maxDiff = 4096

    def test_00_fixture_bytes_exact(self) -> None:
        self.assertEqual((FIXTURE / "Main.hs").read_text(encoding="utf-8"), MAIN_SRC)
        self.assertFalse(
            (FIXTURE / "Worker.hs").exists(),
            "single-source lane must not grow a Worker.hs import",
        )
        readme = (FIXTURE / "README.md").read_text(encoding="utf-8")
        for marker in (
            "skip is not acceptance",
            "UNRUN",
            "fresh originals",
            "explicitly NOT",
            "BLOCKED-ON-SHARED",
        ):
            self.assertIn(marker, readme, f"README missing honesty marker: {marker}")

    def test_01_gate_shape_markers(self) -> None:
        self.assertIn("{-# NOINLINE planWorker #-}", MAIN_SRC)
        self.assertIn("planWorker :: Int -> Int -> Int", MAIN_SRC)
        self.assertIn("if x < y then x * 3 - y else (x + y) * 2", MAIN_SRC)
        for leg in (
            "print (planWorker 3 10)",
            "print (planWorker 10 3)",
            "print (planWorker maxBound 2)",
            "print (planWorker minBound (-5))",
        ):
            self.assertIn(leg, MAIN_SRC)
        # The mutants really change the binding (literal / branch class).
        self.assertIn("x * 4 - y", MUTANT_LITERAL_SRC)
        self.assertNotIn("x * 3 - y", MUTANT_LITERAL_SRC)
        self.assertIn("if x > y", MUTANT_BRANCH_SRC)
        self.assertNotIn("if x < y", MUTANT_BRANCH_SRC)
        for mutant in (MUTANT_LITERAL_SRC, MUTANT_BRANCH_SRC):
            self.assertIn("{-# NOINLINE planWorker #-}", mutant)
            self.assertNotEqual(mutant.encode(), MAIN_SRC.encode())

    def test_02_worker_identity_recorded_not_guessed(self) -> None:
        # Raw workers are `$w`-prefixed: the recorded name is never the
        # source-level name and never a TBD sentinel.
        self.assertTrue(EXPECTED_WORKER_PLAN["name"].startswith("$w"))
        self.assertNotEqual(EXPECTED_WORKER_PLAN["name"], "planWorker")
        self.assertNotIn("TBD", EXPECTED_WORKER_PLAN["name"])
        self.assertEqual(
            EXPECTED_WORKER_PLAN,
            {"unit": "main", "module": "Main", "name": "$wplanWorker", "ns": "v"},
        )
        readme = (FIXTURE / "README.md").read_text(encoding="utf-8")
        self.assertIn("$wplanWorker", readme)
        self.assertIn("case <#", readme)

    def test_03_oracle_bytes_recorded(self) -> None:
        # Pinned interpreted-run bytes: both branches, overflow, negative.
        self.assertEqual(EXPECTED_OUT, b"-1\n26\n2\n-9223372036854775803\n")
        self.assertEqual(MUTANT_LITERAL_OUT, b"2\n26\n2\n5\n")
        self.assertEqual(MUTANT_BRANCH_OUT, b"26\n27\n9223372036854775803\n-10\n")
        for blob in (EXPECTED_OUT, MUTANT_LITERAL_OUT, MUTANT_BRANCH_OUT):
            self.assertNotEqual(blob, b"")
        self.assertNotEqual(MUTANT_LITERAL_OUT, EXPECTED_OUT)
        self.assertNotEqual(MUTANT_BRANCH_OUT, EXPECTED_OUT)

    def test_04_wire_contract_matches_adopted_adr(self) -> None:
        adr = ADR.read_text(encoding="utf-8")
        self.assertIn(PLAN_DESCRIPTOR, adr)
        self.assertIn(PLAN_PROFILE, adr)
        self.assertIn(PLAN_GATE, adr)
        self.assertIn(PLAN_RECEIPT_PATH, adr)
        self.assertIn("NO `t1` field", adr)
        for key in PLAN_RECEIPT_KEYS:
            self.assertIn(key, adr, f"receipt key absent from ADR: {key}")
        self.assertNotIn("t1", PLAN_RECEIPT_KEYS)
        # Exact wire shapes: no extra keys, exact limits/reserved/ABI.
        self.assertEqual(
            PLAN_RECEIPT_KEYS,
            frozenset({
                "plan_receipt_schema",
                "worker",
                "source_sha256",
                "plan_sha256",
                "emitted_class",
                "class_sha256",
            }),
        )
        self.assertEqual(PLAN_ADMISSION_KEYS, frozenset({
            "worker", "doc_sha256", "source_sha256", "gate"}))
        self.assertEqual(
            PLAN_LIMITS, {"max_slots": 16, "max_instructions": 64, "max_labels": 16})
        self.assertEqual(
            PLAN_RESERVED,
            [
                {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
            ],
        )
        goal29 = GOAL29.read_text(encoding="utf-8").lower()
        self.assertIn("whole-method", goal29)
        self.assertIn("three disjoint writers", goal29)

    def test_05_legacy_plus1_lane_untouched(self) -> None:
        legacy = LEGACY_TEST.read_text(encoding="utf-8")
        for key in LEGACY_RECEIPT_KEYS:
            self.assertIn(key, legacy, f"legacy receipt key moved: {key}")
        self.assertIn("$wapplySucc", legacy)
        single_main = (LEGACY_SINGLE / "Main.hs").read_text(encoding="utf-8")
        self.assertIn("applySucc n = n + 1", single_main)
        self.assertIn("{-# NOINLINE applySucc #-}", single_main)

    def test_06_pinned_ghc_pin(self) -> None:
        if not PINNED_GHC.is_file():
            msg = f"LOUD SKIP: pinned GHC absent: {PINNED_GHC}"
            print(f"[native-plan] {msg}", flush=True)
            self.skipTest(msg)
        digest = hashlib.sha256(PINNED_GHC.read_bytes()).hexdigest()
        self.assertEqual(digest, PINNED_GHC_SHA256, "REFUSED: pinned GHC sha mismatch")

    def test_07_receipt_validator_accepts_bound_jar(self) -> None:
        with tempfile.TemporaryDirectory(prefix="planmvp-") as td:
            jar = _synthetic_jar(Path(td))
            receipt = validate_plan_receipt(jar, MAIN_SRC.encode("utf-8"))
            self.assertEqual(receipt["plan_receipt_schema"], 1)
            self.assertEqual(receipt["worker"], EXPECTED_WORKER_PLAN)

    def test_08_receipt_validator_refuses(self) -> None:
        source_bytes = MAIN_SRC.encode("utf-8")
        with tempfile.TemporaryDirectory(prefix="planmvp-") as td:
            tmp = Path(td)
            # Missing receipt -> BLOCKED signal, never a pass.
            with self.assertRaises(PlanReceiptMissing):
                validate_plan_receipt(
                    _synthetic_jar(tmp, with_receipt=False),
                    source_bytes,
                )
            # Extra `t1` key (T1 cross-coupling) refused.
            bad = dict(_base_receipt(tmp))
            bad["t1"] = "coupled"
            with self.assertRaisesRegex(AssertionError, "REFUSED"):
                validate_plan_receipt(_synthetic_jar(tmp, receipt=bad), source_bytes)
            # Mutated source bytes (wrong-literal class) refused on binding.
            with self.assertRaisesRegex(AssertionError, "source_sha256"):
                validate_plan_receipt(
                    _synthetic_jar(tmp), MUTANT_LITERAL_SRC.encode("utf-8"))
            # Tampered plan bytes refused on plan hash.
            jar = tmp / "tampered.jar"
            with zipfile.ZipFile(_synthetic_jar(tmp), "r") as src:
                with zipfile.ZipFile(jar, "w") as zf:
                    for name in src.namelist():
                        data = src.read(name)
                        if name == PLAN_PATH:
                            data = b'{"plan_schema":1,"tampered":true}'
                        zf.writestr(name, data)
            with self.assertRaisesRegex(AssertionError, "plan_sha256"):
                validate_plan_receipt(jar, source_bytes)
            # Wrong worker identity refused.
            bad = dict(_base_receipt(tmp))
            bad["worker"] = {
                "unit": "main", "module": "Main",
                "name": "planWorker", "ns": "v",
            }
            with self.assertRaisesRegex(AssertionError, "worker"):
                validate_plan_receipt(_synthetic_jar(tmp, receipt=bad), source_bytes)
            # Missing embedded plan refused.
            with self.assertRaisesRegex(AssertionError, "embedded plan"):
                validate_plan_receipt(
                    _synthetic_jar(tmp, with_plan=False), source_bytes)


def _base_receipt(tmp: Path) -> dict:
    return {
        "plan_receipt_schema": 1,
        "worker": dict(EXPECTED_WORKER_PLAN),
        "source_sha256": hashlib.sha256(MAIN_SRC.encode("utf-8")).hexdigest(),
        "plan_sha256": hashlib.sha256(b'{"plan_schema":1}').hexdigest(),
        "emitted_class": "hs/Main.class",
        "class_sha256": hashlib.sha256(b"\xca\xfe\xba\xbe").hexdigest(),
    }


class NativePlanLeasedBatch(unittest.TestCase):
    """Behavior legs: ONE integration leased batch only (see module doc)."""

    maxDiff = 4096

    def test_10_control_hello(self) -> None:
        """Control: the installed command still builds/runs hello exactly."""
        cmd = need_leased(self)
        need_plan_route(self)
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "np-control-")
        tmp = demo.fresh_work(self, "np-control-tmp-")
        home = demo.fresh_work(self, "np-control-home-")
        demo.install_fixture(self, demo.FIXTURES / "hello" / "Main.hs",
                             work / "Main.hs", demo.HELLO_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=home)
        cpl = demo.run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                             demo.COMPILE_TIMEOUT, env)
        self.assertEqual(cpl.returncode, 0, f"control compile failed\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "np-control-run-")
        import shutil
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = demo.run_child(self, logdir, "run",
                             [demo.resolve_java(), "-jar", "Main.jar"], elsewhere,
                             demo.RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, demo.HELLO_OUT, b""), f"log: {logdir}")

    def test_11_plan_jar_runs_both_branches(self) -> None:
        """Acceptance: wired plan-route compile -> ONLY jar copied ->
        sandboxed `java -jar` prints exactly EXPECTED_OUT, empty
        stderr, rc 0, with the hash-bound protocol receipt. Attribution
        requires the receipt; absent it the leg records
        BLOCKED-ON-SHARED, and a present-but-unbound receipt is
        refused (FAIL)."""
        cmd = need_leased(self)
        route = need_plan_route(self)
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "np-mvp-")
        tmp = demo.fresh_work(self, "np-mvp-tmp-")
        home = demo.fresh_work(self, "np-mvp-home-")
        demo.install_fixture(self, FIXTURE / "Main.hs", work / "Main.hs", MAIN_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=home)
        cpl = demo.run_child(self, logdir, "compile",
                             [cmd, "Main.hs", *route], work,
                             demo.COMPILE_TIMEOUT, env)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"plan-route compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        import shutil
        elsewhere = demo.fresh_work(self, "np-mvp-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        run = demo.run_child(self, logdir, "run",
                             [demo.resolve_java(), "-jar", "Main.jar"], elsewhere,
                             demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, EXPECTED_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        # Stdout equality is an independent functional check only: it
        # cannot attribute the plan route by itself. Attribution
        # requires the hash-bound protocol receipt; a
        # present-but-unbound receipt is refused (FAIL), never
        # accepted on keywords or filename presence.
        try:
            validate_plan_receipt(jar, (work / "Main.hs").read_bytes())
        except PlanReceiptMissing as exc:
            msg = f"BLOCKED-ON-SHARED: {exc}"
            print(f"[native-plan] {msg}", flush=True)
            self.skipTest(msg)

    def test_12_mutants_never_accepted_as_original(self) -> None:
        """Mutant refusal: a shape-changed source is NEVER accepted as
        the original bytes. Each mutant compile through the wired
        route must EITHER be refused loudly (nonzero rc, NO final
        jar) OR build a jar whose receipt binds the MUTANT source
        and whose run output equals the mutant's own recorded oracle
        bytes — output equal to EXPECTED_OUT is a FAIL (see U3)."""
        cmd = need_leased(self)
        route = need_plan_route(self)
        import shutil
        for tag, src, out in (
            ("literal", MUTANT_LITERAL_SRC, MUTANT_LITERAL_OUT),
            ("branch", MUTANT_BRANCH_SRC, MUTANT_BRANCH_OUT),
        ):
            with self.subTest(mutant=tag):
                logdir = demo.case_log(self)
                work = demo.fresh_work(self, f"np-mut-{tag}-")
                tmp = demo.fresh_work(self, f"np-mut-{tag}-tmp-")
                home = demo.fresh_work(self, f"np-mut-{tag}-home-")
                (work / "Main.hs").write_text(src, encoding="utf-8")
                env = demo.clean_env(tmpdir=tmp, homedir=home)
                cpl = demo.run_child(self, logdir, "compile",
                                     [cmd, "Main.hs", *route], work,
                                     demo.COMPILE_TIMEOUT, env)
                demo.retain_build(logdir, "compile",
                                  work / "Main.hs", work / "Main.jar")
                jar = work / "Main.jar"
                if cpl.returncode != 0 or not jar.is_file():
                    self.assertNotEqual(cpl.returncode, 0,
                                        f"{tag}: jar without rc 0 is incoherent")
                    self.assertFalse(jar.exists(),
                                     f"{tag}: refused build left a FINAL jar")
                    continue
                elsewhere = demo.fresh_work(self, f"np-mut-{tag}-run-")
                shutil.copy(jar, elsewhere / "Main.jar")
                run = demo.run_child(
                    self, logdir, "run",
                    [demo.resolve_java(), "-jar", "Main.jar"], elsewhere,
                    demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=home))
                self.assertEqual(run.returncode, 0)
                self.assertNotEqual(
                    run.stdout, EXPECTED_OUT,
                    f"{tag}: mutant jar accepted AS ORIGINAL (refusal failure)")
                self.assertEqual(run.stdout, out,
                                 f"{tag}: mutant output != mutant oracle")
                try:
                    validate_plan_receipt(jar, (work / "Main.hs").read_bytes())
                except PlanReceiptMissing as exc:
                    print(f"[native-plan] BLOCKED-ON-SHARED: {exc}", flush=True)
                    self.skipTest(f"BLOCKED-ON-SHARED: {exc}")
