# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.8: the lazy-semantics audit, with controls.

Programs from the frozen Goal 0022 corpus, read as regression inputs, are
compiled by the frontend and the compiler at both levels. A Goal 0005-shaped
positive program (`S07Data`) and N02Unknown (still refused for function values)
give no violation when their manifests record refusals as the compiler emits
them. Freeze §14 Revision 3 admits updatable thunks/CAFs: N01Thunk therefore
compiles with those bindings not refused, and the audit must report them
(same surface as the admitted-thunk control below). The controls also flip
every `refused` binding in manifests to `function`, which is what a compiler
that admitted a still-refused form would record: the audit must report the
function value (N02Unknown).

Run through `make goal0005-tests`, inside `nix develop`, after `make frontend jvm`.
"""
from __future__ import annotations

import copy
import importlib.util
import json
import os
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

SPEC = importlib.util.spec_from_file_location("goal0005_audit", ROOT / "scripts" / "goal0005_audit.py")
audit = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(audit)

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
CORPUS_0022 = ROOT / "oracle" / "0022" / "corpus"
TIMEOUT = 600


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def build(program: str, work: Path) -> tuple[dict, dict]:
    docs, manifests = {}, {}
    for level in ("-O0", "-O1"):
        d = work / f"{program}{level}"
        (d / "src").mkdir(parents=True)
        sources = sorted(p for p in (CORPUS_0022 / program).glob("*.hs") if p.name != "Main.hs")
        for s in sources:
            (d / "src" / s.name).write_bytes(s.read_bytes())
        fe = procgroup.run([str(FRONTEND), "--jstg-out", str(d / "jstg"), level, "-no-link", "-outputdir", str(d / "ghc"),
                            *[s.name for s in sources]], cwd=d / "src", timeout=TIMEOUT, env=sanitize_env())
        if fe.returncode != 0:
            raise AssertionError(fe.stderr)
        paths = sorted(str(p) for p in (d / "jstg").glob("*.jstg.json"))
        c = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]),
                           "ghcjvm.compiler.Main", "--jar", str(d / "p.jar"), *paths], timeout=TIMEOUT)
        if c.returncode != 0:
            raise AssertionError(c.stderr)
        docs[level] = [json.loads(Path(p).read_bytes()) for p in paths]
        with zipfile.ZipFile(d / "p.jar") as z:
            manifests[level] = [json.loads(z.read(n)) for n in sorted(z.namelist()) if n.endswith(".link.json")]
    return docs, manifests


def flipped(manifests: dict) -> dict:
    out = copy.deepcopy(manifests)
    for level in out:
        for m in out[level]:
            for b in m["bindings"]:
                if b["kind"] == "refused":
                    b["kind"] = "function"
    return out


class Audit(unittest.TestCase):
    _tmp = tempfile.TemporaryDirectory()
    _built: dict = {}

    def program(self, name: str) -> tuple[dict, dict]:
        if name not in self._built:
            self._built[name] = build(name, Path(self._tmp.name))
        return self._built[name]

    def test_refused_forms_and_a_positive_program_give_no_violation(self) -> None:
        for name in ("S07Data", "N02Unknown"):
            with self.subTest(program=name):
                docs, manifests = self.program(name)
                self.assertEqual(audit.audit(f"{name}.entry", docs, manifests), [])

    def test_an_admitted_thunk_is_reported(self) -> None:
        """N01Thunk builds under Goal 0006 admission; Goal 0005 audit still flags it."""
        docs, manifests = self.program("N01Thunk")
        violations = audit.audit("N01Thunk.entry", docs, manifests)
        self.assertTrue(any("updatable" in v for v in violations), violations)
        # Same surface if a still-refused kind were flipped to admitted:
        self.assertTrue(any("updatable" in v for v in audit.audit("N01Thunk.entry", docs, flipped(manifests))),
                        violations)

    def test_an_admitted_function_value_is_reported(self) -> None:
        docs, manifests = self.program("N02Unknown")
        violations = audit.audit("N02Unknown.entry", docs, flipped(manifests))
        self.assertTrue(any("used as a value" in v for v in violations), violations)


if __name__ == "__main__":
    unittest.main()
