# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.3, §2: controls for the negative corpus's tooling.

`scripts/goal0005_negative.py` decides whether a tool's run matches one level
of a case's EXPECT, expands argv placeholders and applies mutations. Each check
here is seen failing on a planted mismatch. No build or JVM run is needed.
"""
from __future__ import annotations

import importlib.util
import json
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
_SPEC = importlib.util.spec_from_file_location("goal0005_negative", ROOT / "scripts" / "goal0005_negative.py")
negative = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(negative)


class VerdictControls(unittest.TestCase):
    EXPECT = {"tool": "build", "phase": "link", "status": 5, "diagnostic": "N01X.table is refused"}

    @staticmethod
    def result(code: int, stderr: str) -> subprocess.CompletedProcess:
        return subprocess.CompletedProcess([], code, "", stderr)

    def test_a_matching_refusal_passes(self) -> None:
        """Control for the three below."""
        self.assertEqual(negative.verdict(self.EXPECT, self.result(5, "link refused: N01X.table is refused: thunk"), None), [])

    def test_a_wrong_phase_fails(self) -> None:
        self.assertNotEqual(negative.verdict(self.EXPECT, self.result(4, "N01X.table is refused"), None), [])

    def test_a_wrong_substring_fails(self) -> None:
        self.assertNotEqual(negative.verdict(self.EXPECT, self.result(5, "N01X.entry is refused"), None), [])

    def test_a_successful_run_fails(self) -> None:
        self.assertNotEqual(negative.verdict(self.EXPECT, self.result(0, ""), None), [])

    def test_a_partial_jar_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            for name in ("src", "jstg", "program.jar.building"):
                (out / name).mkdir()
            self.assertNotEqual(negative.verdict(self.EXPECT, self.result(5, "N01X.table is refused"), out), [])

    def test_an_expect_with_an_undocumented_phase_fails(self) -> None:
        wrong = dict(self.EXPECT, phase="load")
        self.assertNotEqual(negative.verdict(wrong, self.result(5, "N01X.table is refused"), None), [])


class Placeholders(unittest.TestCase):
    def test_a_placeholder_expands_to_its_values(self) -> None:
        values = {"driver": ["python3", "ghc_jvm.py"], "modules": ["A.hs", "B.hs"]}
        self.assertEqual(negative.expand(["{driver}", "build", "{modules}"], values),
                         ["python3", "ghc_jvm.py", "build", "A.hs", "B.hs"])

    def test_a_placeholder_inside_an_argument_is_refused(self) -> None:
        with self.assertRaises(ValueError):
            negative.expand(["--out={out}"], {"out": ["x"]})

    def test_an_unknown_placeholder_is_refused(self) -> None:
        with self.assertRaises(KeyError):
            negative.expand(["{jar}"], {})


class DeepText(unittest.TestCase):
    BODY = {"e": "lit", "lit": {"l": "number", "type": "int", "value": "7"}}

    def test_the_body_sits_under_exactly_depth_cases_with_distinct_binders(self) -> None:
        for depth in (0, 1, 3):
            node = json.loads(negative.deep_text(self.BODY, depth))
            ords = []
            while node.get("e") == "case":
                self.assertEqual(sorted(node), ["alt_type", "alts", "binder", "e", "scrut"])
                ords.append(node["binder"]["id"]["ord"])
                node = node["alts"][0]["rhs"]
            self.assertEqual((node, len(ords), len(set(ords))), (self.BODY, depth, depth))


class ManifestEdits(unittest.TestCase):
    def jar(self, tmp: Path) -> Path:
        jar = tmp / "in.jar"
        manifest = {"rts_abi": "ghc-jvm-rts-0.2-draft",
                    "bindings": [{"id": {"name": "scale"}, "kind": "function"}, {"id": {"name": "entry"}, "kind": "function"}]}
        with zipfile.ZipFile(jar, "w") as z:
            z.writestr("hs/main/Lib.link.json", json.dumps(manifest))
            z.writestr("hs/main/Lib.class", b"class bytes")
        return jar

    @staticmethod
    def manifest(jar: Path) -> dict:
        with zipfile.ZipFile(jar) as z:
            return json.loads(z.read("hs/main/Lib.link.json"))

    def test_dropping_an_identity_removes_only_that_binding(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out.jar"
            negative.rewrite_manifests(self.jar(Path(tmp)), out, negative.drop_identity({"module": "Lib", "names": ["scale"]}))
            self.assertEqual([b["id"]["name"] for b in self.manifest(out)["bindings"]], ["entry"])
            with zipfile.ZipFile(out) as z:
                self.assertEqual(z.read("hs/main/Lib.class"), b"class bytes")

    def test_dropping_an_absent_identity_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(RuntimeError):
                negative.rewrite_manifests(self.jar(Path(tmp)), Path(tmp) / "out.jar",
                                           negative.drop_identity({"module": "Lib", "names": ["nothing"]}))

    def test_another_rts_abi_is_written(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out.jar"
            negative.rewrite_manifests(self.jar(Path(tmp)), out, negative.other_rts_abi({"rts_abi": "other"}))
            self.assertEqual(self.manifest(out)["rts_abi"], "other")


if __name__ == "__main__":
    unittest.main()
