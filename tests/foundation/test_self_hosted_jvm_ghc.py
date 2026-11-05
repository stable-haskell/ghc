# SPDX-License-Identifier: Apache-2.0
"""Goal 0033 Stage 2 self-hosted JVM GHC bootstrap verification tests.

Verifies that `.build/deliverables/ghc-on-jvm.jar` is a self-hosted JVM-resident
Haskell compiler JAR containing the Haskell compiler modules (`ClassFileWriter`,
`JarWriter`, `EnvelopePackager`, `ModuleTailLower`, `FinishedMethod`,
`PlanModel`, `LinkMetadata`, `MetadataReachability`, `MetadataPrunePlan`,
`Jstg.Ast`, `Jstg.Json`, `Jstg.SrcLocRewrite`, `Main`, and `base`-only `bytestring`/`containers`
shims) compiled to JVM bytecode with 0 refused bindings, executes with zero
Python in `PATH` (`INV-COMP-006`), and produces byte-for-byte identical output
JARs to Stage 1 (`.build/native-cli/bin/jvm-unknown-java25-ghc`) in both normal
and `--prune` modes.
"""

from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path
import stat
import subprocess
import tempfile
import unittest
import zipfile


REPO_ROOT = Path(__file__).resolve().parents[2]
BUILD_ROOT = REPO_ROOT / ".build"
STAGE2_JAR = BUILD_ROOT / "deliverables" / "ghc-on-jvm.jar"
STAGE1_BIN = BUILD_ROOT / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
SAMPLE_JSTG = (
    REPO_ROOT / "tests" / "e2e" / "fixtures-finished-method" / "hello-main.jstg.json"
)

EXPECTED_COMPILER_MODULES = (
    "ClassFileWriter",
    "JarWriter",
    "EnvelopePackager",
    "ModuleTailLower",
    "FinishedMethod",
    "PlanModel",
    "LinkMetadata",
    "MetadataReachability",
    "MetadataPrunePlan",
    "Jstg.Ast",
    "Jstg.Json",
    "Jstg.SrcLocRewrite",
    "Main",
    "Data.ByteString",
    "Data.ByteString.Builder",
    "Data.Map.Strict",
    "Data.IntMap.Strict",
    "Data.IntSet",
    "Data.Set",
)


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _ensure_stage2_jar() -> None:
    if STAGE2_JAR.is_file():
        return
    classpath = os.pathsep.join(
        [
            str(BUILD_ROOT / "jvm" / "compiler"),
            str(BUILD_ROOT / "jvm" / "rts"),
            str(BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"),
        ]
    )
    subprocess.run(
        [
            "java",
            "--enable-native-access=ALL-UNNAMED",
            "-Xmx2g",
            "-cp",
            classpath,
            "ghcjvm.compiler.SelfHostedBootstrapDriver",
            "--repo-root",
            str(REPO_ROOT),
            "--out",
            str(STAGE2_JAR),
        ],
        cwd=REPO_ROOT,
        check=True,
    )


def _make_poisoned_python_env(shim_dir: Path) -> dict[str, str]:
    shim_dir.mkdir(parents=True, exist_ok=True)
    for name in ("python", "python3"):
        shim = shim_dir / name
        shim.write_text("#!/bin/sh\nexit 99\n", encoding="utf-8")
        shim.chmod(
            shim.stat().st_mode
            | stat.S_IXUSR
            | stat.S_IXGRP
            | stat.S_IXOTH
        )
    env = dict(os.environ)
    orig_path = env.get("PATH", "")
    env["PATH"] = f"{shim_dir}{os.pathsep}{orig_path}" if orig_path else str(shim_dir)
    return env


class SelfHostedJvmGhcTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_stage2_jar()

    def test_stage2_jar_structure_and_zero_refused_bindings(self) -> None:
        self.assertTrue(
            STAGE2_JAR.is_file(),
            f"Missing Stage 2 self-hosted compiler JAR: {STAGE2_JAR}",
        )
        self.assertTrue(zipfile.is_zipfile(STAGE2_JAR))

        with zipfile.ZipFile(STAGE2_JAR, "r") as zf:
            names = set(zf.namelist())
            self.assertIn("META-INF/MANIFEST.MF", names)
            self.assertIn("META-INF/ghcjvm/entry.json", names)
            self.assertIn("ghcjvm/rts/JarMain.class", names)
            self.assertIn(
                "ghcjvm/compiler/SelfHostedBootstrapDriver$RuntimeHostIo.class",
                names,
            )

            manifest_text = zf.read("META-INF/MANIFEST.MF").decode("utf-8")
            self.assertIn("Main-Class: ghcjvm.rts.JarMain", manifest_text)

            entry = json.loads(zf.read("META-INF/ghcjvm/entry.json").decode("utf-8"))
            self.assertEqual(entry.get("declaring_module"), "Main")
            self.assertEqual(entry.get("schema"), 1)
            self.assertTrue(entry.get("io"))
            entry_ident = entry.get("entry", {})
            self.assertEqual(entry_ident.get("unit"), "main")
            self.assertEqual(entry_ident.get("module"), ":Main")
            self.assertEqual(entry_ident.get("name"), "main")

            for module in EXPECTED_COMPILER_MODULES:
                rel = module.replace(".", "/")
                class_entry = f"hs/main/{rel}.class"
                link_entry = f"hs/main/{rel}.link.json"
                self.assertIn(
                    class_entry,
                    names,
                    f"Missing compiled class entry {class_entry} in {STAGE2_JAR}",
                )
                self.assertIn(
                    link_entry,
                    names,
                    f"Missing link metadata entry {link_entry} in {STAGE2_JAR}",
                )
                link_doc = json.loads(zf.read(link_entry).decode("utf-8"))
                refused = [
                    b
                    for b in link_doc.get("bindings", [])
                    if b.get("kind") == "refused" or "refusal" in b
                ]
                self.assertEqual(
                    refused,
                    [],
                    f"Expected 0 refused bindings in {link_entry}, got: {refused}",
                )

    def test_stage2_version_banner(self) -> None:
        proc = subprocess.run(
            [
                "java",
                "--enable-native-access=ALL-UNNAMED",
                "-jar",
                str(STAGE2_JAR),
                "--version",
            ],
            cwd=REPO_ROOT,
            capture_output=True,
            text=True,
            timeout=60,
            check=False,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        self.assertIn("ghc-on-jvm", proc.stdout)
        self.assertIn("Stage 2", proc.stdout)

    def test_stage1_stage2_byte_identity_and_no_python(self) -> None:
        self.assertTrue(
            STAGE1_BIN.is_file(),
            f"Missing Stage 1 native binary: {STAGE1_BIN}",
        )
        self.assertTrue(
            SAMPLE_JSTG.is_file(),
            f"Missing sample JSTG fixture: {SAMPLE_JSTG}",
        )

        with tempfile.TemporaryDirectory(prefix="ghc-on-jvm-stage2-test-") as tmp:
            tmp_dir = Path(tmp)
            env = _make_poisoned_python_env(tmp_dir / "poison-bin")

            # Verify the poisoned python shim actually fails with exit code 99
            shim_check = subprocess.run(
                ["python3", "--version"],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(shim_check.returncode, 99)

            stage1_jar = tmp_dir / "Stage1.jar"
            stage2_jar = tmp_dir / "Stage2.jar"

            res_s1 = subprocess.run(
                [str(STAGE1_BIN), "-o", str(stage1_jar), str(SAMPLE_JSTG)],
                cwd=REPO_ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=120,
                check=False,
            )
            self.assertEqual(res_s1.returncode, 0, msg=res_s1.stderr)

            res_s2 = subprocess.run(
                [
                    "java",
                    "--enable-native-access=ALL-UNNAMED",
                    "-Xmx1g",
                    "-jar",
                    str(STAGE2_JAR),
                    "-o",
                    str(stage2_jar),
                    str(SAMPLE_JSTG),
                ],
                cwd=REPO_ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=120,
                check=False,
            )
            self.assertEqual(res_s2.returncode, 0, msg=res_s2.stderr)

            self.assertEqual(
                _sha256(stage1_jar),
                _sha256(stage2_jar),
                "Stage 1 and Stage 2 unpruned output JARs must be byte-for-byte identical",
            )

            run_s2 = subprocess.run(
                [
                    "java",
                    "--enable-native-access=ALL-UNNAMED",
                    "-jar",
                    str(stage2_jar),
                ],
                cwd=REPO_ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=60,
                check=False,
            )
            self.assertEqual(run_s2.returncode, 0, msg=run_s2.stderr)
            self.assertEqual(run_s2.stdout, "Hello JVM!\n")

            stage1_pruned = tmp_dir / "Stage1Pruned.jar"
            stage2_pruned = tmp_dir / "Stage2Pruned.jar"

            res_s1_pruned = subprocess.run(
                [
                    str(STAGE1_BIN),
                    "--prune",
                    "-o",
                    str(stage1_pruned),
                    str(SAMPLE_JSTG),
                ],
                cwd=REPO_ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=180,
                check=False,
            )
            self.assertEqual(res_s1_pruned.returncode, 0, msg=res_s1_pruned.stderr)

            res_s2_pruned = subprocess.run(
                [
                    "java",
                    "--enable-native-access=ALL-UNNAMED",
                    "-Xmx1g",
                    "-jar",
                    str(STAGE2_JAR),
                    "--prune",
                    "-o",
                    str(stage2_pruned),
                    str(SAMPLE_JSTG),
                ],
                cwd=REPO_ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=180,
                check=False,
            )
            self.assertEqual(res_s2_pruned.returncode, 0, msg=res_s2_pruned.stderr)

            self.assertEqual(
                _sha256(stage1_pruned),
                _sha256(stage2_pruned),
                "Stage 1 and Stage 2 --prune output JARs must be byte-for-byte identical",
            )

            run_s2_pruned = subprocess.run(
                [
                    "java",
                    "--enable-native-access=ALL-UNNAMED",
                    "-jar",
                    str(stage2_pruned),
                ],
                cwd=REPO_ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=60,
                check=False,
            )
            self.assertEqual(run_s2_pruned.returncode, 0, msg=run_s2_pruned.stderr)
            self.assertEqual(run_s2_pruned.stdout, "Hello JVM!\n")


if __name__ == "__main__":
    unittest.main()
