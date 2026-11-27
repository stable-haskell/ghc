# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the JSTG2 wire-schema
contract fuzzer (``scripts/run_jstg_contract_fuzz.py``, INV-QUAL-002/003).

Regression: the seeded mutation replay is byte-deterministic (the exact
same seed regenerates the exact same 256+ mutants with the same
verdicts), and the committed ``pos.*`` corpus baseline reproduces its
known-good verdict (validator exit 0 over every fixture) -- a drift in
either the generator or the validator fails loudly instead of silently
changing what "refused" means.

Positive (``+``): real emitted corpus documents satisfy the full wire
contract -- schema conformance is valid, the canonical round-trip is
deterministic, home-unit binder isolation holds, and the ``--ref-doc``
set carries zero duplicate binders across modules; boundary case: a
binder shared by same-module revisions (O0/O1 pairs) stays legal while
the same identity transplanted into another module is flagged.

Negative (``-``): every seeded corrupt/adversarial mutant -- injected
foreign-unit binders, duplicate binder IDs, truncated JSON, unknown
closure tags, cyclic/dangling thunk refs, out-of-range ordinals -- is
refused with a nonzero exit and zero crashes (no traceback/panic
markers), so malformed wire input fails closed deterministically.
"""

import copy
import importlib.util
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
SEED = 20261127
COUNT = 256

CRASH_MARKERS = (
    "Traceback (most recent call last)",
    "Uncaught exception",
    "Exception in thread",
    "panic:",
    "Segmentation fault",
    "java.lang.NullPointerException",
)


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


fuzz = _load("run_jstg_contract_fuzz")


class ContractFuzzRegressionTests(unittest.TestCase):
    """Regression: seeded replay determinism and the valid corpus baseline."""

    def test_seeded_replay_is_byte_deterministic(self):
        # Repro guard (INV-QUAL-007 regression leg): the exact failing
        # input for this verifier would be a seed whose mutants change
        # shape or verdict between runs; regeneration must be identical.
        corpus = fuzz.discover_corpus(max_corpus=48)
        self.assertTrue(corpus, "no corpus documents discovered")
        tmp = Path(tempfile.mkdtemp(prefix="jstg-triad-repro-"))
        try:
            first = fuzz.generate_mutants(corpus, SEED, COUNT, tmp / "a")
            second = fuzz.generate_mutants(corpus, SEED, COUNT, tmp / "b")
            self.assertEqual(len(first), COUNT)
            self.assertEqual(len(second), COUNT)
            for (_, path_a), (_, path_b) in zip(first, second):
                self.assertEqual(path_a.read_bytes(), path_b.read_bytes(),
                                 "seed %d not deterministic" % SEED)
            kinds = {cls for cls, _ in first}
            self.assertEqual(
                kinds, {name for name, _ in fuzz.MUTATION_CLASSES},
                "mutation classes without cover: %s" % kinds)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_mutate_without_closure_node_never_raises_typeerror(self):
        # Regression (INV-QUAL-007): bind-only documents without a "closure"
        # node previously caused _first_closure() -> None -> TypeError on
        # node["kind"] = ... instead of clean KeyError/fallback handling.
        import random
        doc = {
            "bindings": [
                {
                    "kind": "bind",
                    "binds": [
                        {
                            "binder": {"id": {"entity": "internal", "mod": "M", "name": "x", "occ": "v", "ord": 0, "pkg": "main"}},
                            "rhs": {"kind": "var", "var": {"entity": "global", "module": "M", "name": "y", "ns": "v", "unit": "main"}},
                        }
                    ],
                }
            ]
        }
        rng = random.Random(17)
        mutated = 0
        for i in range(64):
            try:
                cls, blob = fuzz.mutate(doc, rng, i)
            except (IndexError, KeyError):
                continue
            self.assertIn(cls, {name for name, _ in fuzz.MUTATION_CLASSES})
            self.assertTrue(blob)
            mutated += 1
        self.assertGreater(mutated, 0, "expected valid mutations on closure-free doc")

    def test_valid_corpus_baseline_reproduces(self):
        # Known-good baseline replay: every committed positive fixture
        # must validate clean; a validator drift that newly refuses a
        # good document is a regression in the oracle itself.
        corpus = fuzz.discover_corpus(max_corpus=48)
        self.assertTrue(corpus, "no corpus documents discovered")
        rc, blob = fuzz.run_validator(corpus)
        self.assertNotEqual(rc, "TIMEOUT", "validator timeout over corpus")
        self.assertEqual(rc, 0, "validator refused valid corpus: %s"
                         % blob[-800:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, blob)


class ContractFuzzPositiveTests(unittest.TestCase):
    """Positive (``+``): valid documents satisfy the whole wire contract."""

    def test_bounded_corpus_keeps_all_fixtures_plus_compact_boot_docs(self):
        # Positive (+) boundary: bounded discovery retains every committed
        # fixture document and keeps deterministic sorted order.
        unbounded = fuzz.discover_corpus(max_corpus=0)
        bounded = fuzz.discover_corpus(max_corpus=48)
        self.assertTrue(bounded)
        self.assertLessEqual(len(bounded), max(48, len(unbounded)))
        fixtures = [p for p in unbounded if p.parent.name == "fixtures"]
        for fx in fixtures:
            self.assertIn(fx, bounded)

    def test_end_to_end_contract_and_fuzz_pass(self):
        tmp = Path(tempfile.mkdtemp(prefix="jstg-triad-positive-"))
        try:
            proc = subprocess.run(
                [sys.executable, str(SCRIPTS / "run_jstg_contract_fuzz.py"),
                 "--seed", str(SEED), "--count", str(COUNT),
                 "--work", str(tmp / "work")],
                cwd=str(REPO), capture_output=True, timeout=600)
            blob = (proc.stdout.decode("utf-8", "replace")
                    + proc.stderr.decode("utf-8", "replace"))
            self.assertEqual(proc.returncode, 0, blob[-2000:])
            self.assertIn("PASS", blob)
            self.assertIn("256/256 refused", blob)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_corpus_contract_checks_are_clean(self):
        # Valid boundary: canonical round-trip, home-unit isolation,
        # in-document uniqueness and cross-module disjointness all hold
        # over the real corpus.
        corpus = fuzz.discover_corpus(max_corpus=48)
        failures = fuzz.check_corpus(corpus)
        self.assertEqual(failures, [])

    def test_same_module_sharing_legal_cross_module_flagged(self):
        # Boundary between legal sharing and collision: the O0/O1
        # same-module revision pairs share binders (never linked
        # together), but the identical binder transplanted into a
        # different module's document is a V3.6 duplicate.
        corpus = fuzz.discover_corpus(max_corpus=48)
        by_module = {}
        for path in corpus:
            doc = json.loads(path.read_text(encoding="utf-8"))
            by_module.setdefault((doc["module"]["unit"],
                                  doc["module"]["name"]), []).append(doc)
        mods = sorted(by_module)
        self.assertGreaterEqual(len(mods), 2, "need two modules to compare")
        donor = by_module[mods[0]][0]
        host = copy.deepcopy(by_module[mods[1]][0])
        ident = next(iter(fuzz.top_binders(donor)))[0]
        target = host["bindings"][0]
        if target.get("kind") == "string":
            target["binder"]["id"] = copy.deepcopy(ident)
        else:
            target["binds"][0]["binder"]["id"] = copy.deepcopy(ident)
        host["module"] = {"unit": host["module"]["unit"],
                          "name": host["module"]["name"]}
        from jstg2 import canonical as _canonical
        raw = {0: _canonical.render(donor), 1: _canonical.render(host)}
        tmp = Path(tempfile.mkdtemp(prefix="jstg-triad-boundary-"))
        try:
            paths = []
            for key, blob in raw.items():
                path = tmp / ("doc%d.jstg.json" % key)
                path.write_bytes(blob)
                paths.append(path)
            flagged = fuzz.check_corpus(paths)
            self.assertTrue(
                any("V3.6" in line for line in flagged),
                "cross-module duplicate not flagged: %s" % flagged)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class ContractFuzzNegativeTests(unittest.TestCase):
    """Negative (``-``): corrupt/adversarial mutants fail closed."""

    @staticmethod
    def _mutants_per_class(corpus, per_class=4):
        import random
        rng = random.Random(SEED)
        bases = []
        for path in corpus:
            try:
                from jstg2 import canonical as _canonical
                bases.append(_canonical.parse(path.read_bytes()))
            except Exception:
                continue
        out = {name: [] for name, _ in fuzz.MUTATION_CLASSES}
        guard = 0
        index = 0
        while (any(len(v) < per_class for v in out.values())
               and guard < 5000):
            guard += 1
            index += 1
            try:
                cls, blob = fuzz.mutate(rng.choice(bases), rng, index)
            except (IndexError, KeyError):
                continue
            if len(out[cls]) < per_class:
                out[cls].append(blob)
        missing = [k for k, v in out.items() if not v]
        if missing:
            raise AssertionError("no mutants for classes %s" % missing)
        return out

    def test_each_adversarial_class_refused_without_crash(self):
        # Every invalid/malformed/corrupt/adversarial class is refused
        # (nonzero exit with a finding per file) and never crashes the
        # validator: rejection is deterministic and fail-closed.
        corpus = fuzz.discover_corpus(max_corpus=48)
        per_class = self._mutants_per_class(corpus)
        tmp = Path(tempfile.mkdtemp(prefix="jstg-triad-negative-"))
        try:
            paths = []
            for cls, blobs in per_class.items():
                for num, blob in enumerate(blobs):
                    path = tmp / ("%s-%d.jstg.json" % (cls, num))
                    path.write_bytes(blob)
                    paths.append(path)
            rc, blob = fuzz.run_validator(paths)
            self.assertNotEqual(rc, "TIMEOUT", "validator timeout")
            self.assertNotEqual(rc, 0, "validator accepted corrupt mutants")
            names = {p.name for p in paths}
            refused = set()
            for line in blob.splitlines():
                head = line.split(":", 1)[0].rsplit("/", 1)[-1]
                if head in names:
                    refused.add(head)
            missing = sorted(names - refused)
            self.assertEqual(missing, [],
                             "adversarial mutants accepted: %s" % missing)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, blob, marker)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_zero_bind_document_and_below_quota_rejected(self):
        # Negative (-) refusal: empty-binding documents cannot supply fuzz
        # mutants and sub-256 CLI quotas fail closed with exit status 2.
        tmp = Path(tempfile.mkdtemp(prefix="jstg-triad-negdoc-"))
        try:
            empty_doc = tmp / "empty.jstg.json"
            empty_doc.write_text('{"bindings":[]}', encoding="utf-8")
            with self.assertRaises(RuntimeError):
                fuzz.generate_mutants([empty_doc], SEED, 8, tmp / "muts")
            proc = subprocess.run(
                [sys.executable, str(SCRIPTS / "run_jstg_contract_fuzz.py"),
                 "--count", "16"],
                cwd=str(REPO), capture_output=True, timeout=30)
            self.assertEqual(proc.returncode, 2)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_truncated_and_unknown_tag_rejected(self):
        # Focused refusal probes: truncated JSON bytes and an unknown
        # expression tag can never validate, whatever the seed.
        corpus = fuzz.discover_corpus()
        raw = corpus[0].read_bytes()
        bad = [raw[: max(1, len(raw) // 3)],
               raw.replace(b'"e":"', b'"e":"frobnicate-', 1)]
        self.assertNotEqual(bad[1], raw, "no expression node to corrupt")
        tmp = Path(tempfile.mkdtemp(prefix="jstg-triad-refusal-"))
        try:
            paths = []
            for num, blob in enumerate(bad):
                path = tmp / ("refuse-%d.jstg.json" % num)
                path.write_bytes(blob)
                paths.append(path)
            rc, blob = fuzz.run_validator(paths)
            self.assertNotEqual(rc, 0, "corrupt input accepted")
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, blob, marker)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
