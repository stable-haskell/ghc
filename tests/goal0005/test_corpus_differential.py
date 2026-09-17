# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.1, §7.2, §7.5, §7.8: the positive corpus, differentially.

The runner first refuses if any corpus file or expected output is untracked or
modified at `HEAD` (freeze §7.4). Then, for every program under
`oracle/0005/corpus/` whose `CATEGORY` names a §7.2 row, at `-O0` and `-O1`:

* no program module carries an `OPTIONS` pragma;
* the program builds through `scripts/ghc_jvm.py build` (frontend, validator,
  compiler, link check), runs, exits 0, and prints output byte-identical to
  `oracle/0005/expected/<P><level>.out`; it also exits 0 under `-Xverify:all`;
* the classifier confirms the primary category with no well-formedness error,
  and refuses documents whose `opt`/`opt_flags` differ from a pragma-free
  reference module built by the same frontend at that level;
* no two programs share a feature vector at either level, and two programs in
  one category differ at both levels in a component the category's predicate
  names or in their primop sets (the §7.5 declared bound);
* the audit finds no unrefused out-of-scope form;
* every program's feature vector at each level hashes to the value recorded in
  `oracle/0005/verdict-digest.json`, so a classifier or frontend change that
  moves a verdict is refused here rather than found by a reviewer (freeze §7.5
  makes a changed verdict an invalidating revision; round F, finding 1).

Control: the expected outputs distinguish programs, so a JAR that printed
another program's output would fail the comparison. Every positive program's
output is distinct, which `test_expected_outputs_distinguish_programs` asserts
exactly. It did not hold when round D looked (finding 1): P04DoubleLitCase and
P04FloatLitCase were mirror programs printing the same `343333211`, and the
control then asked only that two outputs differ somewhere in the corpus, which
no non-degenerate corpus could fail. P04FloatLitCase's last term now carries a
different weight, so it prints `643333211`; its `code` calls and constants are
untouched, so the A6 property frozen at `ad843fe5` is still exercised.

Not covered, as freeze §2 requires stating:
* one argument per program, its `ARGS`; other inputs are not run, beyond what
  a program's entry computes from that argument;
* -O0 and -O1 only; other GHC flags are not built;
* standard output and the exit status are compared; standard error is not;
* the native side is not re-run: the expected outputs were captured once by
  `scripts/goal0005_expected.py`;
* the JVM runs use `-Xmx1g`, and `-Xverify:all`; not `-Xint`, another
  collector or a smaller stack (tests/goal0005/test_stack.py and
  test_local_loops.py run the deep and loop programs that way);
* distinctness is the classifier's feature vector and the §7.5 declared bound
  (a named component or the primop set), not a semantic difference;
* one host, one JDK and one frontend build; the compiler and runtime are
  built from the working tree, which the untracked-file check does not cover;
* the verdict digest covers the **feature vector** only. Freeze §7.5's word is
  "verdict", which is broader: a change to a program's secondary categories, its
  local known functions or its `r2` flag that left every vector untouched would
  move a verdict and pass here, caught only by the primary-category assertion
  above (round G, finding 3, which observed that this bound was stated in
  `oracle/0005/AC-STATUS.md` but not, as the convention requires, here).

It runs in `make goal0005-tests`, and so in `make check`; `make goal0005-corpus`
runs it alone. Inside `nix develop`.
"""
from __future__ import annotations

import hashlib
import importlib.util
import itertools
import json
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / "scripts" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


classify = _load("goal0005_classify")
audit = _load("goal0005_audit")

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
# Outside CORPUS and EXPECTED on purpose: `unclean()` scans both, so a digest
# kept there would make this runner and the negative one refuse to start on the
# next run after the digest changed.
DIGEST = ROOT / "oracle" / "0005" / "verdict-digest.json"
TIMEOUT = 900
REF_SOURCE = ("-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
              "module Ref (entry) where\nimport GHC.Exts\nentry :: Int# -> Int#\nentry n = n +# 1#\n")
_WORK = tempfile.TemporaryDirectory()


def positives() -> list[Path]:
    return sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text().strip().startswith("P"))


def modules(program: Path) -> list[Path]:
    return sorted(p for p in program.glob("*.hs") if p.name != "Main.hs")


def unclean() -> str:
    return subprocess.run(["git", "status", "--porcelain", "--untracked-files=all", "--", str(CORPUS), str(EXPECTED)],
                          cwd=ROOT, capture_output=True, text=True, check=True, timeout=120).stdout


def reference() -> dict[str, list[str]]:
    """`opt_flags` of a pragma-free module built at each level (freeze §7.5)."""
    ref = {}
    for level in classify.LEVELS:
        work = Path(_WORK.name) / f"reference{level}"
        (work / "src").mkdir(parents=True)
        (work / "src" / "Ref.hs").write_text(REF_SOURCE, encoding="utf-8")
        r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link",
                           "-outputdir", str(work / "ghc"), "Ref.hs"], cwd=work / "src", timeout=TIMEOUT, env=sanitize_env())
        if r.returncode != 0:
            raise AssertionError(f"reference module failed at {level}:\n{r.stderr[-3000:]}")
        [doc] = sorted((work / "jstg").glob("*.jstg.json"))
        ref[level] = json.loads(doc.read_bytes())["opt_flags"]
    return ref


def build(program: Path, level: str) -> tuple[subprocess.CompletedProcess, Path]:
    out = Path(_WORK.name) / f"{program.name}{level}"
    r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{program.name}.entry",
                       level, *map(str, modules(program))], timeout=TIMEOUT)
    return r, out


def launch(jar: Path, program: Path, *jvm: str) -> subprocess.CompletedProcess:
    args = (program / "ARGS").read_text().strip()
    extra = [x for opt in jvm for x in ("--jvm", opt)]
    return procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", *extra, str(jar),
                          f"{program.name}.entry", args], timeout=TIMEOUT)


def documents(out: Path) -> list[dict]:
    return [json.loads(p.read_bytes()) for p in sorted((out / "jstg").glob("*.jstg.json"))]


def manifests(jar: Path) -> list[dict]:
    with zipfile.ZipFile(jar) as z:
        return [json.loads(z.read(n)) for n in sorted(z.namelist()) if n.endswith(".link.json")]


class Corpus(unittest.TestCase):
    def test_every_positive_program_passes_at_both_levels(self) -> None:
        self.assertEqual(unclean(), "", "oracle/0005 corpus or expected outputs are untracked or modified at HEAD")
        ref = reference()
        vectors: dict = {}
        seen: dict = {}
        digests: dict = {}
        for program in positives():
            primary = (program / "CATEGORY").read_text().strip()
            with self.subTest(program=program.name):
                self.assertEqual(classify.scan_pragmas(modules(program)), [])
                docs, mans = {}, {}
                for level in classify.LEVELS:
                    r, out = build(program, level)
                    self.assertEqual(r.returncode, 0, f"{level} build:\n{r.stderr[-3000:]}")
                    jar = out / "program.jar"
                    run = launch(jar, program)
                    self.assertEqual(run.returncode, 0, f"{level} run:\n{run.stderr[-3000:]}")
                    self.assertEqual(run.stdout.encode(), (EXPECTED / f"{program.name}{level}.out").read_bytes(), level)
                    verify = launch(jar, program, "-Xverify:all")
                    self.assertEqual(verify.returncode, 0, f"{level} -Xverify:all:\n{verify.stderr[-3000:]}")
                    docs[level], mans[level] = documents(out), manifests(jar)
                verdict = classify.classify(f"{program.name}.entry", docs, ref)
                self.assertIn(primary, verdict["categories_at_both_levels"], json.dumps(verdict["levels"])[:2000])
                for level in classify.LEVELS:
                    self.assertEqual(verdict["levels"][level]["wellformed_errors"], [], level)
                    key = hashlib.sha256(classify.canonical(verdict["levels"][level]["vector"]).encode()).hexdigest()
                    self.assertNotIn((level, key), vectors, f"shares a vector with {vectors.get((level, key))}")
                    vectors[(level, key)] = program.name
                seen[program.name] = (primary, {lv: verdict["levels"][lv]["vector"] for lv in classify.LEVELS})
                digests[program.name] = {lv: hashlib.sha256(
                    classify.canonical(verdict["levels"][lv]["vector"]).encode()).hexdigest()
                    for lv in classify.LEVELS}
                self.assertEqual(audit.audit(f"{program.name}.entry", docs, mans), [])
        same = [f"{a} {b} {lv}" for (a, (ca, va)), (b, (cb, vb)) in itertools.combinations(sorted(seen.items()), 2)
                if ca == cb for lv in classify.LEVELS if classify.within_category(ca, va[lv], vb[lv]) == "same"]
        self.assertEqual(same, [], "programs in one category that differ in no named component and no primop")
        self.assertEqual(digests, json.loads(DIGEST.read_bytes()),
                         f"the feature vectors moved against {DIGEST.relative_to(ROOT)}; freeze §7.5 makes a "
                         "changed verdict an invalidating revision, so a classifier or frontend change that "
                         "moves one records the verdicts before and after in its own commit and updates this "
                         "file there (round F, finding 1)")

    def test_expected_outputs_distinguish_programs(self) -> None:
        """Control: a JAR that printed another program's output would fail the comparison.

        Asserted as exact distinctness, not as "more than one value" (round D,
        finding 1). The weaker form could not fail for any corpus with two
        differing outputs, and it passed while two programs did collide.
        """
        programs = positives()
        outputs = {(EXPECTED / f"{p.name}-O0.out").read_bytes() for p in programs}
        self.assertEqual(len(outputs), len(programs),
                         "two positive programs share an expected output, so swapping their "
                         "JARs would not be caught")


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
