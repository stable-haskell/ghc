# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A, finding 6 (freeze §7.3 row N08, finding F4): register
overflow in a case continuation is refused, naming the continuation.

GHC 9.14 does not emit this shape from source. No committed positive program, at
either level, has a case whose scrutinee is a case with several alternatives,
and a source program written for it became a join point (recorded in
oracle/0005/evidence/2026-09-15-classifier-round-a/). So this test builds the
shape in the document. It exports N08JoinOverflow, whose join point `finish`
takes `x` and needs 33 free word variables, and rewrites

    let-no-escape finish = \\x -> BODY in case S of { alts: finish k }

into

    case (case S of { alts: k }) of x { DEFAULT -> BODY }

The compiler emits a case with several alternatives in scrutinee position as a
separate continuation block. That block needs `x` and the 33 free variables in
registers, so code generation refuses it.

* At -O0 and -O1, the rewritten document compiles with exit 0 and records the
  refusal of N08JoinOverflow.entry, naming a continuation and more than 32
  registers.
* Control: the unrewritten document's refusal names the join point `finish`
  instead.

Not covered: that GHC never emits the shape (a measurement over the corpus, not
a proof), and the link-time refusal of the rewritten program.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import copy
import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
CLASSPATH = os.pathsep.join(str(ROOT / ".build" / "jvm" / j) for j in ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar"))
SOURCE = ROOT / "oracle" / "0005" / "corpus" / "N08JoinOverflow" / "N08JoinOverflow.hs"
TIMEOUT = 600


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def export(work: Path, level: str) -> Path:
    (work / "src").mkdir(parents=True)
    shutil.copy(SOURCE, work / "src" / SOURCE.name)
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link", "-outputdir", str(work / "ghc"),
                       SOURCE.name], cwd=work / "src", timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"frontend failed at {level}:\n{r.stderr[-2000:]}")
    return work / "jstg" / "N08JoinOverflow.jstg.json"


def to_continuation(node, done: list):
    """Rewrite the join point `finish` and its jumps into a nested case; count rewrites in `done`."""
    if isinstance(node, list):
        return [to_continuation(v, done) for v in node]
    if not isinstance(node, dict):
        return node
    if node.get("e") == "let-no-escape" and node["binds"][0]["binder"]["id"].get("name") == "finish":
        closure = node["binds"][0]["rhs"]
        [x] = closure["args"]
        inner = copy.deepcopy(node["body"])
        assert inner["e"] == "case", inner["e"]
        for alt in inner["alts"]:
            rhs = alt["rhs"]
            assert rhs["e"] == "app" and rhs["fun"].get("name") == "finish", rhs
            [arg] = rhs["args"]
            alt["rhs"] = {"e": "lit", "lit": arg["lit"]}
        done.append(1)
        return {"e": "case", "scrut": inner, "binder": dict(inner["binder"], id=x["id"], reps=x["reps"]),
                "alt_type": {"rep": x["reps"][0], "t": "prim"},
                "alts": [{"binders": [], "con": {"c": "default"}, "rhs": closure["body"]}]}
    return {k: to_continuation(v, done) for k, v in node.items()}


class ContinuationCapacity(unittest.TestCase):
    def compile(self, work: Path, doc: Path):
        return procgroup.run([java(), "-cp", CLASSPATH, "ghcjvm.compiler.Main", "--jar", str(work / "out.jar"), str(doc)],
                             timeout=TIMEOUT)

    def refusals(self, stderr: str) -> list[str]:
        return [line for line in stderr.splitlines() if "refused N08JoinOverflow.entry" in line]

    def test_a_continuation_that_needs_more_registers_is_refused(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                t = Path(tmp)
                original = export(t / "export", level)
                done: list = []
                rewritten = to_continuation(json.loads(original.read_bytes()), done)
                self.assertEqual(len(done), 1)
                doc = t / "rewritten" / original.name
                doc.parent.mkdir()
                # Canonical form, as goal0005_negative writes a mutated document: no trailing newline (V1.1).
                doc.write_text(json.dumps(rewritten, sort_keys=True, separators=(",", ":"), ensure_ascii=False),
                               encoding="utf-8")
                r = self.compile(t, doc)
                self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                lines = self.refusals(r.stderr)
                self.assertTrue(any("continuation of" in line and "needs more than 32 registers" in line for line in lines),
                                r.stderr[-2000:])

    def test_the_join_point_form_names_the_join_point(self) -> None:
        """Control."""
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                t = Path(tmp)
                r = self.compile(t, export(t / "export", level))
                self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                lines = self.refusals(r.stderr)
                self.assertTrue(any("join point finish" in line and "needs more than 32 registers" in line for line in lines),
                                r.stderr[-2000:])
                self.assertFalse(any("continuation of" in line for line in lines), lines)


if __name__ == "__main__":
    unittest.main()
