# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Tier-5 unlock (perf-tier5).

The Tier-5 real-world Haskell macro-benchmark slice
(``benchmarks/suite/tier5/`` layers 1 & 2, ``scripts/run_tier5_suite.py``
``--mode smoke`` differential, and the ``jvm-unknown-java25-ghc``
``-threaded`` frontend-passthrough fix) ships with all three
INV-QUAL-007 legs:

Regression leg: the pinned native oracle-smoke checksums (recorded from
a full green ``--mode oracle-smoke`` run) reproduce on re-run, the
Tier-5 manifest keeps its schema parity (schema string, eleven
families, layer paths, blocked ``aeson-megaparsec`` shape), and the
canonical workload sources keep their pinned SHA-256 digests, so any
source tampering is detected instead of silently accepted.

Positive (+) leg: Tier-5 manifest workloads execute end-to-end under
both the native oracle and the JVM toolchain with byte-identical
multi-seed stdout. Hermetic fixture compilers drive the full
``--mode smoke`` differential path (both compiles, multi-seed runs,
comparison, results JSON) with valid boundary inputs; the live native
oracle re-run reproduces every pinned checksum; the live JVM parity
leg runs whenever ``jvm-unknown-java25-ghc`` is installed and skips
otherwise -- a missing toolchain is never reported as a pass.

Negative (-) leg: ``--mode measure`` STILL fails closed (exit 2) when
any canonical suite cell is at or above the ``2.0x`` sequencing gate
(boundary ``2.0`` refuses, missing data refuses); corrupt or tampered
workload bytes fail closed (SHA-256 mismatch refuses the canonical
source, mutated stdout checksums are rejected, missing checksum lines
raise); invalid ``--family`` selections refuse (exit 2) in every mode;
JVM backend package gaps and stdout divergences fail closed and are
never recorded as passes.
"""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import stat
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts" / "run_tier5_suite.py"
TIER5_MANIFEST = ROOT / "benchmarks" / "suite" / "tier5" / "manifest.json"


def load_runner():
    spec = importlib.util.spec_from_file_location("run_tier5_suite", RUNNER)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


R = load_runner()

# Regression pins: native oracle-smoke checksums from the full green
# unlock run (10 runnable families, 12 variant records, seeds 11/11
# deterministic). The live regression leg re-runs oracle-smoke and
# requires byte-identical reproduction of every pin below.
PINNED_CHECKSUMS: dict[tuple[str, str], int] = {
    ("self-codegen-corpus", "default"): 567960276,
    ("text-utf8-pipeline", "default"): 1836984641,
    ("binary-protocol-codec", "default"): 1303745188,
    ("mtl-service-pipeline", "default"): 1509135001,
    ("alex-happy-parsec-frontends", "table-driven"): 1219853031,
    ("alex-happy-parsec-frontends", "parsec"): 1219853031,
    ("stm-orderbook-p99", "default"): 195020173,
    ("pandoc-doc-convert", "default"): 245389792,
    ("cabal-solver-dryrun", "default"): 1324296887,
    ("bytestring-json-parsec", "stream-scan"): 189713187,
    ("bytestring-json-parsec", "parsec-schema"): 1065833816,
    ("ghc-api-core-lint", "default"): 1041935794,
}

# Regression pins: SHA-256 of the canonical Tier-5 workload sources
# (plus the shared harness and Tier5Util helpers) at unlock time.
# Any tampering changes these digests and fails the tamper leg closed.
PINNED_SOURCE_SHA256: dict[str, str] = {
    "benchmarks/suite/tier5/layer1/alex-happy-parsec-frontends/Main.hs":
        "769a6e61cdb7934a3e11a1222c007bec80f170b39bba841d74e8e13ef963a0e2",
    "benchmarks/suite/tier5/layer1/binary-protocol-codec/Main.hs":
        "304e867f9d88733d545d7d4beda42547fa30558c95175e6e008a043b4c92716a",
    "benchmarks/suite/tier5/layer1/mtl-service-pipeline/Main.hs":
        "d7fdfd912a45ac2724d73b0769fb9ba34c0ffbffcf95ccc35720db0fd65815a8",
    "benchmarks/suite/tier5/layer1/self-codegen-corpus/Main.hs":
        "3f7f02e0e9ca3fcae7c58f949d0ea6dfec0c64fa48c876313c325b8902fdbfe9",
    "benchmarks/suite/tier5/layer1/stm-orderbook-p99/Main.hs":
        "98e31fd8bb53446c53b9c8ebc8a70de45382f6fd785dcf4bc31399fe5100054e",
    "benchmarks/suite/tier5/layer1/text-utf8-pipeline/Main.hs":
        "c2197398bff525b6d9b7c02feeb7e842e166ecf2bbdb425150a8ff678164f1fe",
    "benchmarks/suite/tier5/layer2/bytestring-json-parsec/Main.hs":
        "c5991464f3ccdf0795ce0a87e7d8628441ea0b7fb253f347b9eab4cced2e7948",
    "benchmarks/suite/tier5/layer2/cabal-solver-dryrun/Main.hs":
        "fbecbd2b4451c33388ac6452b6447d7bdae1eb50b1996499ae94a00016837b0f",
    "benchmarks/suite/tier5/layer2/ghc-api-core-lint/Main.hs":
        "90372148277b5e4c14afe8133ca983eda86413ac26a8ee4f3e4aa91d2da2192b",
    "benchmarks/suite/tier5/layer2/pandoc-doc-convert/Main.hs":
        "9c9b80dcccb42d38d17c2fee4f60fa13b378998fecce72261f489012b3fd2798",
    "benchmarks/suite/tier5/Tier5Util.hs":
        "c755c8879713c46f3958f9054cc04c97c36d1dc9b3d3fd68d374e14136bdd76c",
    "benchmarks/harness/BenchmarkHarness.hs":
        "56f0ce5943dccd8677164a45436721fdea7959168996baef2bb628da20243d3e",
}


def native_ghc() -> Path | None:
    """Return the native oracle GHC when present, else None (skip live legs)."""
    default = Path(str(R.DEFAULT_GHC))
    if default.is_file():
        return default
    found = shutil.which("ghc")
    return Path(found) if found else None


def jvm_toolchain() -> tuple[Path | None, str | None]:
    """Return (jvm-ghc, java) when installed, else (None, None)."""
    jvm = shutil.which("jvm-unknown-java25-ghc")
    java = shutil.which("java")
    if jvm is None or java is None:
        return None, None
    return Path(jvm), java


def sha256_of(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def is_canonical_source(relpath: str) -> bool:
    """True only when a workload source matches its pinned SHA-256.

    Corrupt or tampered bytes change the digest and are refused --
    never silently accepted as the canonical corpus.
    """
    expected = PINNED_SOURCE_SHA256.get(relpath)
    if expected is None:
        return False
    target = ROOT / relpath
    if not target.is_file():
        return False
    return sha256_of(target) == expected


def _write(path: Path, text: str, executable: bool = False) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    if executable:
        path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


# Fixture compilers: hermetic stand-ins behind the real runner entry
# point. The fixture native compiler ignores the Haskell sources and
# emits a shell executable whose stdout is a deterministic function of
# --seed; the fixture JVM compiler emits the same program as a "jar"
# script; the fixture java launcher execs ``-jar <jar>`` scripts.
# This drives the REAL differential path (argv construction, both
# compiles, multi-seed runs, byte-identical comparison, results JSON)
# with valid boundary inputs and zero network or toolchain dependence.
_FAKE_NATIVE_GHC = """#!/bin/sh
# Fixture native oracle: -o <exe> wins; the exe honours --seed.
out=""
prev=""
for a in "$@"; do
  if [ "$prev" = "-o" ]; then out="$a"; fi
  prev="$a"
done
[ -n "$out" ] || { echo "fixture-ghc: no -o" >&2; exit 1; }
cat > "$out" <<'EXE'
#!/bin/sh
seed=""
prev=""
for a in "$@"; do
  if [ "$prev" = "--seed" ]; then seed="$a"; fi
  prev="$a"
done
echo "fixture-output seed=$seed"
echo "checksum $((1000 + seed))"
EXE
chmod +x "$out"
"""

_FAKE_JVM_GHC = """#!/bin/sh
# Fixture jvm-unknown-java25-ghc: single entry source, -o <jar>.
out=""
prev=""
for a in "$@"; do
  if [ "$prev" = "-o" ]; then out="$a"; fi
  prev="$a"
done
[ -n "$out" ] || { echo "fixture-jvm: no -o" >&2; exit 1; }
cat > "$out" <<'EXE'
#!/bin/sh
seed=""
prev=""
for a in "$@"; do
  if [ "$prev" = "--seed" ]; then seed="$a"; fi
  prev="$a"
done
echo "fixture-output seed=$seed"
echo "checksum $((1000 + seed))"
EXE
chmod +x "$out"
"""

_FAKE_JVM_DIVERGENT = """#!/bin/sh
# Fixture JVM compiler whose programs disagree with native (adversarial).
out=""
prev=""
for a in "$@"; do
  if [ "$prev" = "-o" ]; then out="$a"; fi
  prev="$a"
done
cat > "$out" <<'EXE'
#!/bin/sh
seed=""
prev=""
for a in "$@"; do
  if [ "$prev" = "--seed" ]; then seed="$a"; fi
  prev="$a"
done
echo "divergent-output seed=$seed"
echo "checksum $((2000 + seed))"
EXE
chmod +x "$out"
"""

_FAKE_JVM_PACKAGE_GAP = """#!/bin/sh
# Fixture JVM compiler refusing outside the boot closure (fail closed).
echo "ghc-jvm-compiler: Could not find module 'Data.Text'" >&2
exit 1
"""

_FAKE_JVM_GENERIC_FAIL = """#!/bin/sh
echo "fixture-jvm: internal error XYZ" >&2
exit 1
"""

_FAKE_JAVA = """#!/bin/sh
# Fixture java launcher: java -jar <jar> <args...> execs the jar script.
jar="$2"
shift 2
exec "$jar" "$@"
"""


class SmokeModeWiringTests(unittest.TestCase):
    """Usage envelope of the new differential ``--mode smoke``."""

    def test_smoke_requires_jvm_ghc(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            code = R.main(["--mode", "smoke", "--out", tmp])
        self.assertEqual(code, 2)

    def test_smoke_rejects_unexecutable_jvm_ghc(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            code = R.main(
                ["--mode", "smoke", "--out", tmp, "--jvm-ghc", "/nonexistent-jvm-ghc"]
            )
        self.assertEqual(code, 2)

    def test_smoke_requires_out(self) -> None:
        code = R.main(["--mode", "smoke", "--jvm-ghc", "jvm-unknown-java25-ghc"])
        self.assertEqual(code, 2)

    def test_smoke_rejects_bad_seeds(self) -> None:
        with self.assertRaises(R.UsageError):
            R.parse_seeds("abc")
        with self.assertRaises(R.UsageError):
            R.parse_seeds("")
        with self.assertRaises(R.UsageError):
            R.parse_seeds("-1,4")
        self.assertEqual(R.parse_seeds(None), [11, 23])
        self.assertEqual(R.parse_seeds("7"), [7])

    def test_smoke_invalid_family_refuses(self) -> None:
        # Negative (-): unknown families refuse in --mode smoke (exit 2).
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            fake_ghc = _write(Path(tmp) / "ghc", "#!/bin/sh\nexit 0\n", executable=True)
            fake = _write(Path(tmp) / "jvm-ghc", "#!/bin/sh\nexit 0\n", executable=True)
            code = R.main(
                [
                    "--mode", "smoke", "--out", str(Path(tmp) / "out"),
                    "--ghc", str(fake_ghc), "--jvm-ghc", str(fake),
                    "--family", "no-such-family",
                ]
            )
        self.assertEqual(code, 2)

    def test_jvm_argv_keeps_canonical_flags(self) -> None:
        # Positive (+): the JVM argv mirrors the native baseline
        # (-O1 -Wall -Werror, harness demotion, -threaded -rtsopts),
        # carries every import directory as a joined -i token (a lone
        # -i would leak into the driver source positionals), names the
        # single canonical entry source, and never passes --make
        # (the driver owns make-closure semantics).
        argv = R.jvm_compile_argv(
            Path("/bin/jvm-ghc"),
            {"id": "x", "path": "layer1/x"},
            Path("/o/x.jar"),
        )
        for flag in ("-O1", "-Wall", "-Werror", "-threaded", "-rtsopts"):
            self.assertIn(flag, argv)
        self.assertIn("-Wno-error=unused-local-binds", argv)
        self.assertNotIn("--make", argv)
        self.assertTrue(any(a.startswith("-i") and len(a) > 2 for a in argv))
        self.assertIn(str(R.TIER5_DIR / "layer1" / "x" / "Main.hs"), argv)
        self.assertEqual(argv[-2:], ["-o", "/o/x.jar"])

    def test_jvm_argv_carries_ghc_package_flags(self) -> None:
        argv = R.jvm_compile_argv(
            Path("/bin/jvm-ghc"),
            {"id": "ghc-api-core-lint", "path": "layer2/ghc-api-core-lint"},
            Path("/o/g.jar"),
            {"ghc_flags": ["-package", "ghc"]},
        )
        self.assertIn("-package", argv)
        self.assertIn("ghc", argv)
        self.assertLess(argv.index("-package"), argv.index(str(
            R.TIER5_DIR / "layer2" / "ghc-api-core-lint" / "Main.hs")))


def _fixture_toolchain(tmp: Path, jvm_script: str) -> tuple[str, str, str]:
    native = str(_write(tmp / "ghc", _FAKE_NATIVE_GHC, executable=True))
    jvm = str(_write(tmp / "jvm-ghc", jvm_script, executable=True))
    java = str(_write(tmp / "java", _FAKE_JAVA, executable=True))
    return native, jvm, java


class DifferentialSmokeHermeticTests(unittest.TestCase):
    """Positive (+) differential leg through fixture compilers (always runs)."""

    def test_differential_pass_byte_identical_multi_seed(self) -> None:
        # Positive (+): both fixture toolchains execute the selected
        # manifest workload end-to-end; stdout is byte-identical on
        # every seed and the checksums match.
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            native, jvm, java = _fixture_toolchain(Path(tmp), _FAKE_JVM_GHC)
            out = str(Path(tmp) / "out")
            code = R.main(
                [
                    "--mode", "smoke", "--out", out,
                    "--ghc", native, "--jvm-ghc", jvm, "--java", java,
                    "--family", "self-codegen-corpus", "--timeout", "60",
                ]
            )
            self.assertEqual(code, 0)
            payload = json.loads(
                (Path(out) / "tier5-differential-smoke-results.json").read_text(
                    encoding="utf-8"))
            self.assertEqual(payload["mode"], "smoke")
            self.assertEqual(len(payload["results"]), 1)
            rec = payload["results"][0]
            self.assertEqual(rec["status"], "pass")
            self.assertEqual(rec["id"], "self-codegen-corpus")
            self.assertEqual(rec["native_checksum"], rec["jvm_checksum"])
            self.assertEqual(rec["seeds"], [11, 23])
            self.assertGreater(rec["native_checksum"], 0)

    def test_differential_mismatch_fails_closed(self) -> None:
        # Negative (-): an adversarial JVM stdout divergence is never
        # recorded as a pass; the run fails closed (exit 1) with a
        # machine-readable smoke-mismatch record.
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            native, jvm, java = _fixture_toolchain(Path(tmp), _FAKE_JVM_DIVERGENT)
            out = str(Path(tmp) / "out")
            code = R.main(
                [
                    "--mode", "smoke", "--out", out,
                    "--ghc", native, "--jvm-ghc", jvm, "--java", java,
                    "--family", "self-codegen-corpus", "--timeout", "60",
                ]
            )
            self.assertEqual(code, 1)
            payload = json.loads(
                (Path(out) / "tier5-differential-smoke-results.json").read_text(
                    encoding="utf-8"))
            statuses = [r["status"] for r in payload["results"]]
            self.assertIn("smoke-mismatch", statuses)
            self.assertNotIn("pass", statuses)

    def test_jvm_package_gap_blocked_never_pass(self) -> None:
        # Negative (-): a JVM backend gap outside the boot closure
        # (e.g. missing Data.Text) is recorded as
        # blocked-jvm-package-gap with the driver diagnostic -- a
        # distinct blocked state, never a pass, never silent.
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            native, jvm, java = _fixture_toolchain(Path(tmp), _FAKE_JVM_PACKAGE_GAP)
            out = str(Path(tmp) / "out")
            code = R.main(
                [
                    "--mode", "smoke", "--out", out,
                    "--ghc", native, "--jvm-ghc", jvm, "--java", java,
                    "--family", "text-utf8-pipeline", "--timeout", "60",
                ]
            )
            self.assertEqual(code, 1)
            payload = json.loads(
                (Path(out) / "tier5-differential-smoke-results.json").read_text(
                    encoding="utf-8"))
            self.assertEqual(payload["results"][0]["status"], "blocked-jvm-package-gap")

    def test_jvm_generic_compile_failure_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            native, jvm, java = _fixture_toolchain(Path(tmp), _FAKE_JVM_GENERIC_FAIL)
            out = str(Path(tmp) / "out")
            code = R.main(
                [
                    "--mode", "smoke", "--out", out,
                    "--ghc", native, "--jvm-ghc", jvm, "--java", java,
                    "--family", "self-codegen-corpus", "--timeout", "60",
                ]
            )
            self.assertEqual(code, 1)
            payload = json.loads(
                (Path(out) / "tier5-differential-smoke-results.json").read_text(
                    encoding="utf-8"))
            self.assertEqual(payload["results"][0]["status"], "jvm-compile-failed")


class MeasureGateNegativeTests(unittest.TestCase):
    """Negative (-) leg: the <2.0x sequencing gate still fails closed."""

    def _history(self, cells: dict) -> Path:
        tmp = Path(tempfile.mkdtemp(prefix="tier5-tri-"))
        path = tmp / "perf.json"
        path.write_text(
            json.dumps({"schema_version": 1, "snapshots": [{"id": "tri", "cells": cells}]}),
            encoding="utf-8",
        )
        return path

    def test_measure_refuses_cell_at_or_above_gate(self) -> None:
        hist = self._history({"a:default": {"warm_ratio": 2.0, "cold_ratio": 1.0}})
        self.assertEqual(R.main(["--mode", "measure", "--perf-history", str(hist)]), 2)

    def test_measure_refuses_boundary_exactly_two(self) -> None:
        # Boundary: exactly 2.0x is NOT below the gate -- it refuses.
        _, violations = R.check_measure_gate(
            {"snapshots": [{"id": "b", "cells": {
                "a:default": {"warm_ratio": 1.9999, "cold_ratio": 2.0}}}]})
        self.assertEqual(len(violations), 1)

    def test_measure_refuses_missing_data(self) -> None:
        _, violations = R.check_measure_gate(
            {"snapshots": [{"id": "m", "cells": {
                "a:default": {"warm_ratio": None, "cold_ratio": 1.0}}}]})
        self.assertTrue(any("missing data" in v for v in violations))

    def test_measure_admits_below_gate(self) -> None:
        hist = self._history({"a:default": {"warm_ratio": 1.5, "cold_ratio": 1.99}})
        self.assertEqual(R.main(["--mode", "measure", "--perf-history", str(hist)]), 0)

    def test_live_history_gate_is_self_consistent(self) -> None:
        # The shipped gate logic must agree with itself on the live
        # canonical history: recomputed violations equal reported ones,
        # and --mode measure exits 2 exactly when violations exist.
        history = R.load_perf_history(Path(R.DEFAULT_PERF_HISTORY))
        _, violations = R.check_measure_gate(history)
        cells = history["snapshots"][-1]["cells"]
        recomputed = sum(
            1
            for cell in cells.values()
            for key in ("warm_ratio", "cold_ratio")
            if cell.get(key) is None or cell.get(key) >= R.GATE_RATIO
        )
        self.assertEqual(len(violations), recomputed)
        self.assertEqual(
            R.main(["--mode", "measure"]),
            2 if violations else 0,
        )


class TamperNegativeTests(unittest.TestCase):
    """Negative (-) leg: corrupt/tampered workload bytes fail closed."""

    def test_canonical_sources_match_pins(self) -> None:
        for relpath in PINNED_SOURCE_SHA256:
            self.assertTrue(
                is_canonical_source(relpath), f"canonical source drifted: {relpath}")

    def test_tampered_source_refused(self) -> None:
        # A single flipped byte changes the SHA-256 digest, so the
        # tampered copy is refused as non-canonical -- never accepted.
        relpath = "benchmarks/suite/tier5/Tier5Util.hs"
        raw = (ROOT / relpath).read_bytes()
        tampered = raw[:100] + bytes([raw[100] ^ 0x01]) + raw[101:]
        self.assertNotEqual(hashlib.sha256(tampered).hexdigest(),
                            PINNED_SOURCE_SHA256[relpath])
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            probe = Path(tmp) / "Tier5Util.hs"
            probe.write_bytes(tampered)
            self.assertNotEqual(sha256_of(probe), PINNED_SOURCE_SHA256[relpath])

    def test_unknown_source_refused(self) -> None:
        self.assertFalse(is_canonical_source("benchmarks/suite/tier5/NoSuch.hs"))

    def test_mutated_stdout_checksum_rejected(self) -> None:
        # Flipping one checksum digit must be detected: the mutated
        # stdout no longer agrees with the valid oracle output.
        valid = "fixture-output seed=11\nchecksum 1011\n"
        mutated = "fixture-output seed=11\nchecksum 1012\n"
        self.assertEqual(R.validate_smoke_output(valid), 1011)
        self.assertNotEqual(
            R.validate_smoke_output(mutated), R.validate_smoke_output(valid))

    def test_missing_checksum_raises(self) -> None:
        with self.assertRaises(ValueError):
            R.validate_smoke_output("fixture-output seed=11\nno checksum here\n")


class ManifestRegressionTests(unittest.TestCase):
    """Regression leg: manifest schema parity with the unlock baseline."""

    EXPECTED_IDS = {
        "self-codegen-corpus", "text-utf8-pipeline", "binary-protocol-codec",
        "mtl-service-pipeline", "alex-happy-parsec-frontends",
        "stm-orderbook-p99", "pandoc-doc-convert", "cabal-solver-dryrun",
        "bytestring-json-parsec", "ghc-api-core-lint", "aeson-megaparsec",
    }

    def test_manifest_schema_parity(self) -> None:
        manifest = R.load_tier5_manifest()
        self.assertEqual(manifest.get("schema"), "ghcjvm-native-jvm-suite-manifest-v1")
        families = manifest.get("families", [])
        self.assertEqual(len(families), 11)
        self.assertEqual({f["id"] for f in families}, self.EXPECTED_IDS)
        for family in families:
            self.assertEqual(family.get("tier"), 5)
            self.assertIn(family.get("layer"), (1, 2))
            self.assertTrue(
                str(family.get("path", "")).startswith(f"layer{family['layer']}/"))

    def test_blocked_family_shape_parity(self) -> None:
        manifest = R.load_tier5_manifest()
        blocked = [f for f in manifest["families"]
                   if f.get("status") == "blocked-pending-pin-approval"]
        self.assertEqual([f["id"] for f in blocked], ["aeson-megaparsec"])
        self.assertEqual(blocked[0].get("variants"), [])

    def test_pinned_checksum_shape(self) -> None:
        self.assertEqual(len(PINNED_CHECKSUMS), 12)
        for (fid, variant), checksum in PINNED_CHECKSUMS.items():
            self.assertIsInstance(checksum, int)
            self.assertGreater(checksum, 0)
            self.assertIn(fid, self.EXPECTED_IDS)

    def test_smoke_smaller_than_full_scale(self) -> None:
        # Real-corpus boundary: every smoke parameter stays strictly
        # below its full-scale value.
        manifest = R.load_tier5_manifest()
        for family, bench in R.runnable_families(manifest):
            if bench is None:
                continue
            for key, sval in bench["smoke_parameters"].items():
                self.assertLess(
                    sval, bench["parameters"][key],
                    f"{family['id']}.{key} smoke not smaller than full")


class LiveOracleRegressionTests(unittest.TestCase):
    """Regression leg: live native re-run reproduces every pinned checksum."""

    @unittest.skipUnless(native_ghc() is not None, "native GHC oracle required")
    def test_oracle_smoke_reproduces_pins(self) -> None:
        ghc = native_ghc()
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            out = str(Path(tmp) / "out")
            code = R.main(
                ["--mode", "oracle-smoke", "--out", out,
                 "--ghc", str(ghc), "--timeout", "600"]
            )
            self.assertEqual(code, 0)
            payload = json.loads(
                (Path(out) / "tier5-smoke-results.json").read_text(encoding="utf-8"))
            live = {(r["id"], r.get("variant", "default")): r.get("checksum")
                    for r in payload["results"] if r.get("status") == "pass"}
            self.assertEqual(set(live), set(PINNED_CHECKSUMS),
                             "live oracle-smoke record set drifted from pins")
            for key, expected in PINNED_CHECKSUMS.items():
                self.assertEqual(
                    live[key], expected,
                    f"checksum regression for {key[0]}/{key[1]}: "
                    f"live={live[key]} pinned={expected}")

    @unittest.skipUnless(native_ghc() is not None, "native GHC oracle required")
    def test_live_measure_gate_still_closed(self) -> None:
        # The shipped canonical history still violates the <2.0x gate
        # today, so --mode measure must still refuse (exit 2). When the
        # suite genuinely reaches <2.0x across the board this leg goes
        # green-admitted and must be updated to the new snapshot.
        _, violations = R.check_measure_gate(
            R.load_perf_history(Path(R.DEFAULT_PERF_HISTORY)))
        self.assertGreater(len(violations), 0)
        self.assertEqual(R.main(["--mode", "measure"]), 2)


class LiveJvmParityTests(unittest.TestCase):
    """Positive (+) JVM leg: runs only when the toolchain is installed."""

    @unittest.skipUnless(jvm_toolchain()[0] is not None,
                         "jvm-unknown-java25-ghc not installed; "
                         "native-oracle parity only")
    def test_jvm_backend_parity_when_available(self) -> None:
        jvm, java = jvm_toolchain()
        assert jvm is not None and java is not None
        ghc = native_ghc()
        self.assertIsNotNone(ghc, "JVM parity also needs the native oracle")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="tier5-tri-") as tmp:
            out = str(Path(tmp) / "out")
            code = R.main(
                ["--mode", "smoke", "--out", out,
                 "--ghc", str(ghc), "--jvm-ghc", str(jvm), "--java", java,
                 "--family", "self-codegen-corpus", "--timeout", "600"]
            )
            self.assertEqual(code, 0)
            payload = json.loads(
                (Path(out) / "tier5-differential-smoke-results.json").read_text(
                    encoding="utf-8"))
            rec = payload["results"][0]
            self.assertEqual(rec["status"], "pass")
            self.assertEqual(rec["native_checksum"],
                             PINNED_CHECKSUMS[("self-codegen-corpus", "default")])


if __name__ == "__main__":
    unittest.main()
