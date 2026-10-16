# SPDX-License-Identifier: Apache-2.0
"""Focused tests for driver receipt consumption + build-JVM lease flags.

Covers ghc_jvm.jvm_build_argv (exact heap/CPU lease argv), docs_fingerprint,
check_receipt dispatch, and validate_docs paths (receipt/user-only, full
fallback, mutation refusal). The positive leg runs a REAL index build (real
jstg2 on canonical synthetic docs, real receipt mint) and asserts the
validator ran on user docs ONLY. No JVM, no network; subprocesses are the
pinned python running repo scripts.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT))
import ghc_jvm  # noqa: E402
import demo_bootlib_index  # noqa: E402
from jstg2 import canonical  # noqa: E402

PINNED = "/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3"


def lib_doc(module="Lib", unit="base"):
    """Minimal JSTG the real validator accepts (shape mirrors R's canonical)."""
    return {
        "bindings": [], "constructors": [], "externals": [], "format": "jstg",
        "interface": {"hash": "0" * 32, "imports": []},
        "module": {"name": module, "unit": unit},
        "opt": "-O1", "opt_flags": [],
        "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "requires": [], "tycons": [], "version": "2.2-draft",
    }


class Argv(unittest.TestCase):
    def test_build_argv_plain(self) -> None:
        self.assertEqual(ghc_jvm.jvm_build_argv("/j", "/c.jar"),
                         ["/j", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                          "-cp", "/c.jar"])

    def test_build_argv_extra_first(self) -> None:
        self.assertEqual(
            ghc_jvm.jvm_build_argv("/j", "/c.jar", ["--enable-native-access=ALL-UNNAMED"]),
            ["/j", "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-XX:ActiveProcessorCount=4", "-cp", "/c.jar"])

    def test_fingerprint_stable_change_missing(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fp-") as tmp:
            a = Path(tmp) / "a.json"
            a.write_text("{}", encoding="utf-8")
            first = ghc_jvm.docs_fingerprint([str(a)])
            self.assertEqual(first, ghc_jvm.docs_fingerprint([str(a)]))
            a.write_text("{\"x\":1}", encoding="utf-8")
            self.assertNotEqual(first, ghc_jvm.docs_fingerprint([str(a)]))
            self.assertIsNone(ghc_jvm.docs_fingerprint([str(a), str(Path(tmp) / "nope")]))


def fake_validator_home(parent: Path) -> Path:
    """A stub jstg2 package exiting per rc file (no real jstg2, no env).

    Control travels by file (the child env is sanitized, so env markers
    would not survive); argv is asserted via the executable_step recorder.
    """
    home = parent / "vhome"
    (home / "jstg2").mkdir(parents=True)
    (home / "jstg2" / "__init__.py").write_text("", encoding="utf-8")
    (home / "jstg2" / "__main__.py").write_text(
        "import sys\n"
        "from pathlib import Path\n"
        "rcf = Path(__file__).resolve().parent / 'rc.txt'\n"
        "raise SystemExit(int(rcf.read_text(encoding='utf-8').strip()) if rcf.is_file() else 0)\n",
        encoding="utf-8")
    (home / "jstg2" / "rc.txt").write_text("0\n", encoding="utf-8")
    return home


class Dispatch(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="reuse-dispatch-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.share = self.tmp / "share"
        self.share.mkdir()
        self.vhome = fake_validator_home(self.tmp)
        (self.tmp / "validator-pythonpath.txt").write_text("", encoding="utf-8")
        self.frontend = self.tmp / "frontend"
        self.frontend.write_bytes(b"fake-frontend")
        self.tools = {"bootlib_index": self.share / "bootlib.index.json",
                      "validator_home": self.vhome,
                      "validator_pythonpath": self.tmp / "validator-pythonpath.txt",
                      "frontend": self.frontend}
        self.lib = self.tmp / "lib.json"
        self.lib.write_text("{}", encoding="utf-8")
        self.calls: list[list[str]] = []
        real_step = ghc_jvm.executable_step

        def record(name, argv, cwd, timeout, env=None):
            self.calls.append([name, *argv])
            return real_step(name, argv, cwd, timeout, env)

        self.patch_step = mock.patch.object(ghc_jvm, "executable_step",
                                            side_effect=record)
        self.patch_step.start()
        self.addCleanup(self.patch_step.stop)

    def docs_of_call(self, i: int) -> list[str]:
        argv = self.calls[i][1:]
        self.assertIn("-B", argv)
        self.assertEqual(argv[2:4], ["-m", "jstg2"])
        return argv[4:]

    def test_missing_receipt_validates_all(self) -> None:
        rc = ghc_jvm.validate_docs(self.tools, [str(self.lib)], [str(self.lib)],
                                   60.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 0)
        self.assertEqual(len(self.calls), 1)
        self.assertEqual(self.docs_of_call(0), [str(self.lib), str(self.lib)])

    def test_garbage_receipt_validates_all(self) -> None:
        (self.share / "validation-receipt.json").write_text("not json\n", encoding="utf-8")
        # check_receipt shells the real reuse: needs a readable index arg shape
        (self.share / "bootlib.index.json").write_text("{}\n", encoding="utf-8")
        rc = ghc_jvm.validate_docs(self.tools, [str(self.lib)], [str(self.lib)],
                                   60.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 0)
        self.assertEqual(len(self.calls), 1)
        self.assertEqual(self.docs_of_call(0), [str(self.lib), str(self.lib)])

    def test_failing_validator_refuses(self) -> None:
        (self.vhome / "jstg2" / "rc.txt").write_text("1\n", encoding="utf-8")
        rc = ghc_jvm.validate_docs(self.tools, [str(self.lib)], [str(self.lib)],
                                   60.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 3)


class PositiveReuse(unittest.TestCase):
    """End to end with a REAL build receipt: user-only validation claimed."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="reuse-positive-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        src = self.tmp / "src"
        src.mkdir()
        for name in ("LibA", "LibB"):
            (src / f"{name}.jstg.json").write_bytes(
                canonical.render(lib_doc(module=name)))
        docs_list = self.tmp / "docs.txt"
        docs_list.write_text("".join(f"{src}/{n}.jstg.json\n" for n in ("LibA", "LibB")),
                             encoding="utf-8")
        self.frontend = self.tmp / "frontend"
        self.frontend.write_bytes(b"fake-frontend-binary")
        self.snap = self.tmp / "snap"
        rc = demo_bootlib_index.main(
            ["build", "--docs-list", str(docs_list), "--snapshot-dir", str(self.snap),
             "--ghc-version", "9.14", "--ghc-src", "/nix/store/fake-src",
             "--frontend", str(self.frontend), "--jstg-abi", "jstg-2.2-draft",
             "--out", str(self.snap / "bootlib.index.json"),
             "--jstg2-home", str(ROOT)])
        self.assertEqual(rc, 0)
        self.receipt = self.snap / "validation-receipt.json"
        self.assertTrue(self.receipt.is_file())
        (self.tmp / "validator-pythonpath.txt").write_text("", encoding="utf-8")
        self.tools = {"bootlib_index": self.snap / "bootlib.index.json",
                      "validator_home": ROOT,
                      "validator_pythonpath": self.tmp / "validator-pythonpath.txt",
                      "frontend": self.frontend}
        self.user = self.tmp / "User.jstg.json"
        self.user.write_bytes(canonical.render(lib_doc(module="User")))
        self.lib_docs = [str(self.snap / "docs" / "LibA.jstg.json"),
                         str(self.snap / "docs" / "LibB.jstg.json")]

    def test_fresh_receipt_validates_user_only(self) -> None:
        fresh, line = ghc_jvm.check_receipt(self.tools)
        self.assertTrue(fresh, line)
        seen: list[list[str]] = []
        real_step = ghc_jvm.executable_step

        def record(name, argv, cwd, timeout, env=None):
            seen.append(list(argv))
            return real_step(name, argv, cwd, timeout, env)

        with mock.patch.object(ghc_jvm, "executable_step", side_effect=record):
            rc = ghc_jvm.validate_docs(self.tools, self.lib_docs, [str(self.user)],
                                       120.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 0)
        self.assertEqual(len(seen), 1)
        self.assertIn("-B", seen[0])
        self.assertEqual(seen[0][4:], [str(self.user)])

    def test_mutation_falls_back_to_full(self) -> None:
        seen: list[list[str]] = []
        real_step = ghc_jvm.executable_step

        def record(name, argv, cwd, timeout, env=None):
            seen.append(list(argv))
            return real_step(name, argv, cwd, timeout, env)

        before = ghc_jvm.docs_fingerprint(self.lib_docs)
        assert before is not None
        mutated = ["0" * 64 for _ in before]
        with mock.patch.object(ghc_jvm, "executable_step", side_effect=record), \
             mock.patch.object(ghc_jvm, "docs_fingerprint",
                               side_effect=[before, mutated, before]):
            rc = ghc_jvm.validate_docs(self.tools, self.lib_docs, [str(self.user)],
                                       120.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 0)
        self.assertEqual(len(seen), 2)
        self.assertIn("-B", seen[0])
        self.assertIn("-B", seen[1])
        self.assertEqual(seen[0][4:], [str(self.user)])
        self.assertEqual(seen[1][4:], self.lib_docs + [str(self.user)])

    def test_mutation_across_full_refuses(self) -> None:
        before = ghc_jvm.docs_fingerprint(self.lib_docs)
        assert before is not None
        mutated = ["0" * 64 for _ in before]
        with mock.patch.object(ghc_jvm, "docs_fingerprint",
                               side_effect=[before, mutated, mutated]):
            rc = ghc_jvm.validate_docs(self.tools, self.lib_docs, [str(self.user)],
                                       120.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 3)


if __name__ == "__main__":
    unittest.main()
