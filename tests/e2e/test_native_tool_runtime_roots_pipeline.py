# SPDX-License-Identifier: Apache-2.0
"""Negative native-CLI regression for an omitted declared tool runtime root.

This is an admitted-controller E2E, not a sandbox mock: clone the bound
installed resource prefix, remove exactly one caller-supplied Nix store root
from the clone's read-only runtime-roots record, then invoke the same leased
native CLI with --home pointing at that clone and the explicit BootJava
validation profile. The installed prefix remains untouched. The expected
result is a real digest-provider refusal before any final JAR is published.

The exact dependency root is supplied by Root as
GHC_JVM_TEST_HASHER_DEP_ROOT. Missing admission inputs are loud skips, never
passes. This test does not run GHC, Java, Nix, or the CLI unless the named
selector is launched under its admitted controller.
"""
from __future__ import annotations

import importlib.util
import json
import os
import re
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASICS_SPEC = importlib.util.spec_from_file_location(
    "native_installed_cli_basics_for_runtime_root_negative",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert BASICS_SPEC is not None and BASICS_SPEC.loader is not None
basics = importlib.util.module_from_spec(BASICS_SPEC)
sys.modules[BASICS_SPEC.name] = basics
BASICS_SPEC.loader.exec_module(basics)

BOOTJAVA_SPEC = importlib.util.spec_from_file_location(
    "native_boot_java_helpers_for_runtime_root_negative",
    ROOT / "tests/e2e/test_native_boot_java_installed_hello_pipeline.py")
assert BOOTJAVA_SPEC is not None and BOOTJAVA_SPEC.loader is not None
bootjava = importlib.util.module_from_spec(BOOTJAVA_SPEC)
sys.modules[BOOTJAVA_SPEC.name] = bootjava
BOOTJAVA_SPEC.loader.exec_module(bootjava)

TAG = "[native-tool-runtime-roots]"
DEP_ENV = "GHC_JVM_TEST_HASHER_DEP_ROOT"
STORE_ROOT = re.compile(
    r"/nix/store/[0-9abcdfghijklmnpqrsvwxyz]{32}-[^/]+\Z")
BOOT_DEADLINE_MS = "60000"
BOOT_HEAP = "2g"
BOOT_PATH = "/usr/bin:/bin"
MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Runtime root probe"\n'
)


def _loud_skip(test: unittest.TestCase, reason: str) -> None:
    print(f"{TAG} SKIP (NOT ACCEPTANCE): {reason}", flush=True)
    test.skipTest(f"SKIP (NOT ACCEPTANCE): {reason}")


def _read_store_paths(path: Path) -> list[str]:
    raw = path.read_bytes()
    text = raw.decode("utf-8", errors="strict")
    return text.splitlines()


def _seed_store_root(seed: str) -> str:
    """Top-level Nix store object containing a declared executable seed."""
    parts = Path(seed).parts
    if len(parts) < 4 or parts[:3] != ("/", "nix", "store"):
        raise ValueError(f"seed is not a /nix/store path: {seed!r}")
    return "/nix/store/" + parts[3]


class NativeToolRuntimeRootsPipeline(unittest.TestCase):
    maxDiff = 4096

    def test_missing_declared_hasher_runtime_root_refuses(self) -> None:
        """Removing only GMP from a resource clone makes the real
        staged BootJava digest-provider call refuse without publishing a
        JAR; the original install and query-seed coverage stay unchanged."""
        dep_root = os.environ.get(DEP_ENV, "")
        if not dep_root:
            _loud_skip(self, f"{DEP_ENV} is not bound by the admitted controller")
        if not STORE_ROOT.fullmatch(dep_root):
            _loud_skip(self, f"{DEP_ENV} is not one canonical Nix store root")
        if not Path(dep_root).is_dir():
            _loud_skip(self, f"bound dependency root is absent: {dep_root}")

        pro = basics._prologue(self, "tool-runtime-root-negative")
        logdir = pro.logdir
        source_prefix = pro.cli.parent.parent
        source_lib = source_prefix / "libexec" / "ghc-jvm"
        source_roots = source_lib / "tool-runtime-read-roots.txt"
        source_seeds = source_lib / "tool-runtime-read-seeds.txt"
        source_jdk = source_lib / "jdk-home.txt"
        source_tools = source_lib / "frontend-tools-path.txt"
        source_supervisor = source_lib / "supervisor-path.txt"
        source_hasher = source_lib / "sha256sum-path.txt"
        source_index = source_prefix / "share" / "ghc-jvm" / "bootlib.index.json"
        required = (source_roots, source_seeds, source_jdk, source_tools,
                    source_supervisor, source_hasher, source_index)
        missing = [str(path) for path in required if not path.is_file()]
        if missing:
            _loud_skip(self, "installed runtime-root resources are absent: " + ", ".join(missing))

        original_roots_bytes = source_roots.read_bytes()
        original_seeds_bytes = source_seeds.read_bytes()
        original_roots = _read_store_paths(source_roots)
        original_seeds = _read_store_paths(source_seeds)
        self.assertTrue(original_roots, "source runtime-roots record is empty")
        self.assertTrue(original_seeds, "source runtime-seeds record is empty")
        self.assertEqual(original_roots.count(dep_root), 1,
                         f"bound dependency root must occur exactly once in source record: {dep_root}")
        self.assertNotIn(dep_root, original_seeds,
                         "the GMP dependency must be a closure root, not a direct query seed")
        seed_roots = {_seed_store_root(seed) for seed in original_seeds}
        self.assertTrue(seed_roots.issubset(set(original_roots)),
                        "source runtime closure does not cover every recorded query seed")
        hasher_path = Path(source_hasher.read_text(encoding="utf-8").strip())
        supervisor_path = Path(source_supervisor.read_text(encoding="utf-8").strip())
        self.assertTrue(hasher_path.is_absolute() and hasher_path.is_file(),
                        f"installed hasher record does not name a file: {hasher_path}")
        self.assertTrue(supervisor_path.is_absolute() and supervisor_path.is_file(),
                        f"installed supervisor record does not name a file: {supervisor_path}")

        clone_parent = basics.demo.fresh_work(self, "native-cli-runtime-root-prefix-")
        clone_prefix = clone_parent / "prefix"
        shutil.copytree(source_prefix, clone_prefix, symlinks=True)
        clone_lib = clone_prefix / "libexec" / "ghc-jvm"
        clone_roots = clone_lib / "tool-runtime-read-roots.txt"
        clone_seeds = clone_lib / "tool-runtime-read-seeds.txt"
        cloned_roots_before = clone_roots.read_bytes()
        cloned_seeds_before = clone_seeds.read_bytes()
        lines = cloned_roots_before.splitlines(keepends=True)
        dep_line = dep_root.encode("ascii")
        matched = [line for line in lines if line.rstrip(b"\n") == dep_line]
        self.assertEqual(len(matched), 1,
                         "clone must contain exactly one complete line for the bound dependency")
        expected_clone_roots = b"".join(
            line for line in lines if line.rstrip(b"\n") != dep_line)
        clone_roots.write_bytes(expected_clone_roots)
        roots_after = _read_store_paths(clone_roots)
        self.assertEqual(roots_after,
                         [root for root in original_roots if root != dep_root],
                         "clone must differ by exactly the one declared dependency root")
        self.assertEqual(clone_seeds.read_bytes(), original_seeds_bytes,
                         "query seeds must remain byte-identical in the clone")
        self.assertTrue(seed_roots.issubset(set(roots_after)),
                        "removing the dependency must leave every query seed covered")
        self.assertEqual(source_roots.read_bytes(), original_roots_bytes,
                         "the original install's runtime-roots record changed")
        self.assertEqual(source_seeds.read_bytes(), original_seeds_bytes,
                         "the original install's runtime-seeds record changed")

        work = basics.demo.fresh_work(self, "native-cli-runtime-root-main-")
        self.assertFalse(work.is_relative_to(ROOT),
                         f"fresh source must stay outside the checkout: {work}")
        self.assertFalse(clone_prefix.is_relative_to(ROOT),
                         f"resource clone must stay outside the checkout: {clone_prefix}")
        source = work / "Main.hs"
        source.write_text(MAIN_SRC, encoding="utf-8")
        final_jar = work / "Main.jar"
        commands = {
            "compile": [
                str(pro.cli), "--home", str(clone_prefix),
                "--boot-java-deadline-ms", BOOT_DEADLINE_MS,
                "--boot-java-heap", BOOT_HEAP,
                "--boot-java-path", BOOT_PATH,
                "--timings", "Main.hs",
            ],
        }
        mutation_path = logdir / "runtime-root-removal.json"
        mutation_path.write_text(json.dumps({
            "dependency_root_removed": dep_root,
            "source_prefix": str(source_prefix),
            "clone_prefix": str(clone_prefix),
            "source_roots_sha256": basics._sha(original_roots_bytes),
            "source_seeds_sha256": basics._sha(original_seeds_bytes),
            "clone_roots_sha256_after_removal": basics._sha(clone_roots.read_bytes()),
            "clone_seeds_sha256": basics._sha(clone_seeds.read_bytes()),
            "roots_removed": 1,
            "query_seed_roots_still_covered": len(seed_roots),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        files = basics._stable_files(pro)
        files.update({
            "source_runtime_roots": source_roots,
            "source_runtime_seeds": source_seeds,
            "source_jdk_record": source_jdk,
            "source_frontend_tools_record": source_tools,
            "source_supervisor_record": source_supervisor,
            "source_hasher_record": source_hasher,
            "source_hasher_binary": hasher_path,
            "source_supervisor_binary": supervisor_path,
            "source_bootlib_index": source_index,
            "clone_cli": clone_prefix / "bin" / pro.cli.name,
            "clone_runtime_roots": clone_roots,
            "clone_runtime_seeds": clone_seeds,
            "clone_jdk_record": clone_lib / "jdk-home.txt",
            "clone_frontend_tools_record": clone_lib / "frontend-tools-path.txt",
            "clone_supervisor_record": clone_lib / "supervisor-path.txt",
            "clone_hasher_record": clone_lib / "sha256sum-path.txt",
            "clone_hasher_binary": hasher_path,
            "clone_supervisor_binary": supervisor_path,
            "clone_bootlib_index": clone_prefix / "share" / "ghc-jvm" / "bootlib.index.json",
            "runtime_root_removal": mutation_path,
        })
        bindings = basics._record_inputs(self, logdir, files=files,
                                         commands=commands)
        compiled = basics._compile(self, pro, "compile", commands["compile"], work)
        basics.demo.retain_build(logdir, "compile", source, final_jar)

        self.assertNotEqual(compiled.returncode, 0,
                            f"missing declared dependency unexpectedly allowed compile\nlog: {logdir}")
        self.assertIn(b"tool digest snapshot refused:", compiled.stderr,
                      f"expected the BootJava digest snapshot refusal; stderr={compiled.stderr!r}\nlog: {logdir}")
        self.assertIn(b"DigestUnavailable", compiled.stderr,
                      f"expected DigestUnavailable in the structured refusal; stderr={compiled.stderr!r}\nlog: {logdir}")
        lines = compiled.stderr.split(b"\n")
        begins, ends = bootjava._boot_java_positions(lines)
        self.assertEqual(len(begins), 1,
                         f"expected exactly one BootJava BEGIN, got {len(begins)}\nlog: {logdir}")
        self.assertEqual(len(ends), 1,
                         f"expected exactly one BootJava END-returned, got {len(ends)}\nlog: {logdir}")
        self.assertLess(begins[0], ends[0],
                        f"BootJava END precedes BEGIN\nlog: {logdir}")
        self.assertFalse(final_jar.exists(),
                         f"a final JAR was published despite the digest refusal\nlog: {logdir}")
        self.assertEqual(source_roots.read_bytes(), original_roots_bytes,
                         "the original install's runtime-roots record changed during compile")
        self.assertEqual(source_seeds.read_bytes(), original_seeds_bytes,
                         "the original install's runtime-seeds record changed during compile")
        self.assertEqual(clone_roots.read_bytes(), expected_clone_roots,
                         "the clone's controlled runtime-roots mutation changed during compile")
        self.assertEqual(clone_seeds.read_bytes(), cloned_seeds_before,
                         "the clone's query seeds changed during compile")
        basics._assert_file_bindings(self, bindings)


if __name__ == "__main__":
    unittest.main()
