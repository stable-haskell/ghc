#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 24: unified prefix installer for the drop-in stock toolchain.

Builds the real ``ghcd`` once with the GHC on ``PATH`` (``-Wall -Werror``,
no ``nix develop``), then drives ``scripts/install_dropin_toolchain.sh``
(``--prefix <dir> --ghcd <bin> [--ghc-java <bin>]``) into fresh temp
prefixes and pins the Goal 0036 lane-24 cutover: a single installer owns
the complete self-locating ``$PREFIX/bin/`` layout (``ghcd``,
``haskell-language-server-wrapper`` + ``haskell-language-server``/``hls``
symlinks, ``ghc``, ``ghc-pkg``, ``cabal``) plus a deterministic
``install-manifest.txt`` of SHA-256 hashes, with zero Python at runtime
(``INV-COMP-006``).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: re-installing into an existing prefix is idempotent --
  same exit status, byte-identical manifest, clean relative symlinks,
  and byte-identical probe output.
* positive (+): the installer lays out every entry (files executable,
  symlinks relative, manifest entries matching recomputed SHA-256);
  with failing ``python``/``python3`` shims on ``PATH``,
  ``ghc --numeric-version``, ``ghc-pkg --numeric-version``,
  ``cabal --numeric-version``,
  ``haskell-language-server-wrapper --numeric-version``,
  ``haskell-language-server --project-ghc-version``,
  ``hls --lsp`` (live JSON-RPC ``initialize`` -> ``shutdown``), and
  ``ghcd --health`` all succeed; the optional ``--ghc-java`` backend is
  installed and receives forwarded ``ghc -c`` argv.
* negative (-): a missing ``--prefix``, a missing ``--ghcd`` flag, a
  dangling ``--ghcd`` path, and an unknown flag all fail closed with a
  nonzero exit, a diagnostic on stderr, zero stdout bytes, and zero
  partial junk left behind (the destination prefix is never created).
"""

from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
INSTALLER = ROOT / "scripts" / "install_dropin_toolchain.sh"
WRAPPER_SRC = ROOT / "native-hs" / "ghcd" / "bin"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

GHCD_FLAGS = STRICT_FLAGS + [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
]

STUB_JAVA_BACKEND = """#!/bin/sh
# Lane-24 test stub only (never installed): records compile argv.
set -eu
for a in "$@"; do
  case "$a" in
    --bogus*) printf 'stub-java-backend: refusing unknown flag %s\\n' "$a" >&2; exit 2 ;;
  esac
done
if [ "${LANE24_JAVA_LOG-}" != "" ]; then
  printf '%s\\n' "$*" >>"$LANE24_JAVA_LOG"
fi
printf 'stub-java-backend: ok\\n'
exit 0
"""

EXPECTED_BIN_FILES = (
    "ghcd",
    "ghc",
    "ghc-pkg",
    "cabal",
    "haskell-language-server-wrapper",
)

EXPECTED_SYMLINKS = (
    "haskell-language-server",
    "hls",
)

LSP_BATCH = [
    {"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {}},
    {"jsonrpc": "2.0", "id": 2, "method": "shutdown", "params": {}},
    {"jsonrpc": "2.0", "method": "exit", "params": {}},
]


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC on PATH")


def _frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def _unframe(out: bytes) -> list[str]:
    """Split Content-Length-framed stdout into bodies; fail on stray bytes."""
    bodies: list[str] = []
    i = 0
    while i < len(out):
        h_end = out.find(b"\r\n\r\n", i)
        if h_end < 0:
            raise AssertionError(
                "unframed trailing bytes (stdout pollution): %r" % out[i:i + 200])
        hdr = out[i:h_end].decode("utf-8", "replace")
        match = re.search(r"Content-Length:\s*(\d+)", hdr, re.IGNORECASE)
        if match is None:
            raise AssertionError("frame without Content-Length: %r" % hdr)
        n = int(match.group(1))
        bodies.append(out[h_end + 4:h_end + 4 + n].decode("utf-8"))
        i = h_end + 4 + n
    return bodies


def _responses_by_id(bodies: list[str]) -> dict:
    by_id: dict = {}
    for raw in bodies:
        try:
            msg = json.loads(raw)
        except json.JSONDecodeError:
            continue
        if isinstance(msg, dict) and "id" in msg:
            by_id[msg["id"]] = msg
    return by_id


def _write_exe(path: Path, text: str) -> None:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)


class InstallCutoverTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="lane24-install-"))
        # Build the real ghcd once; every leg installs from this binary.
        cls.ghcd_bin = cls.tmp / "ghcd-build" / "ghcd"
        cls.ghcd_bin.parent.mkdir(parents=True)
        proc = subprocess.run(
            [cls.ghc] + GHCD_FLAGS
            + ["-j2", "--make", "native-hs/ghcd/GhcdMain.hs",
               "-inative-hs/ghcd", "-inative-hs/declscc",
               "-inative-hs/codegen",
               "-outputdir", str(cls.tmp / "ghcd-obj"),
               "-o", str(cls.ghcd_bin)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=900,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "build ghcd failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
            )
        # Stub compilation backend for the optional --ghc-java leg.
        cls.java_backend = cls.tmp / "java-backend-stub"
        _write_exe(cls.java_backend, STUB_JAVA_BACKEND)
        cls.java_log = cls.tmp / "java-argv.log"
        # Failing python/python3 shims for the INV-COMP-006 legs.
        cls.shimdir = cls.tmp / "nopython"
        cls.shimdir.mkdir(parents=True)
        for name in ("python", "python3"):
            _write_exe(
                cls.shimdir / name,
                "#!/bin/sh\necho '%s is unavailable (INV-COMP-006 probe)' >&2\nexit 1\n" % name,
            )
        cls.counter = 0

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls.tmp), ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def fresh_prefix(cls, tag: str) -> Path:
        cls.counter += 1
        prefix = cls.tmp / ("prefix-%s-%d" % (tag, cls.counter))
        assert not prefix.exists()
        return prefix

    @classmethod
    def run_install(cls, prefix: Path, extra=(), timeout: int = 300):
        return subprocess.run(
            [str(INSTALLER), "--prefix", str(prefix),
             "--ghcd", str(cls.ghcd_bin)] + list(extra),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
        )

    @classmethod
    def prefix_env(cls, prefix: Path, extra: dict | None = None) -> dict:
        env = dict(os.environ)
        env["PATH"] = str(cls.shimdir) + os.pathsep + str(prefix / "bin") \
            + os.pathsep + "/usr/bin" + os.pathsep + "/bin"
        env["LANE24_JAVA_LOG"] = str(cls.java_log)
        if extra:
            env.update(extra)
        return env

    @classmethod
    def run_tool(cls, argv, prefix: Path, payload: bytes | None = None,
                 timeout: int = 120):
        return subprocess.run(
            argv,
            input=payload,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
            env=cls.prefix_env(prefix),
        )

    @classmethod
    def lsp_payload(cls) -> bytes:
        return b"".join(
            _frame(json.dumps(obj).encode("utf-8")) for obj in LSP_BATCH)

    def install_default(self, tag: str) -> Path:
        """Install with the stub Java backend; assert the installer passed."""
        prefix = self.fresh_prefix(tag)
        proc = self.run_install(
            prefix, extra=("--ghc-java", str(self.java_backend)))
        self.assertEqual(
            proc.returncode, 0,
            "installer failed:\n%s" % proc.stderr.decode("utf-8", "replace")[-2000:])
        return prefix

    def read_manifest(self, prefix: Path) -> dict[str, str]:
        manifest = prefix / "install-manifest.txt"
        self.assertTrue(manifest.is_file(), "missing install-manifest.txt")
        entries: dict[str, str] = {}
        raw_lines = manifest.read_text(encoding="utf-8").splitlines()
        self.assertEqual(raw_lines, sorted(raw_lines), "manifest not sorted")
        for line in raw_lines:
            digest, _, name = line.partition("  ")
            self.assertRegex(digest, r"^[0-9a-f]{64}$", "bad digest: %r" % line)
            self.assertTrue(name.startswith("bin/"), "bad entry: %r" % line)
            entries[name] = digest
        return entries

    # -- positive (+) : layout + manifest ---------------------------------

    def test_plus_install_layout_and_manifest(self) -> None:
        prefix = self.install_default("layout")
        bindir = prefix / "bin"
        for name in EXPECTED_BIN_FILES:
            tool = bindir / name
            self.assertTrue(tool.is_file(), "missing $PREFIX/bin/%s" % name)
            self.assertTrue(os.access(str(tool), os.X_OK),
                            "$PREFIX/bin/%s not executable" % name)
        for name in EXPECTED_SYMLINKS:
            link = bindir / name
            self.assertTrue(link.is_symlink(), "%s is not a symlink" % name)
            self.assertEqual(os.readlink(str(link)),
                             "haskell-language-server-wrapper",
                             "%s points at the wrong target" % name)
        backend = bindir / "jvm-unknown-java25-ghc-java"
        self.assertTrue(backend.is_file(), "missing --ghc-java backend")
        self.assertTrue(os.access(str(backend), os.X_OK))
        entries = self.read_manifest(prefix)
        expected = {"bin/%s" % n for n in EXPECTED_BIN_FILES}
        expected.add("bin/jvm-unknown-java25-ghc-java")
        self.assertEqual(set(entries), expected)
        for name, digest in entries.items():
            data = (prefix / name).read_bytes()
            self.assertEqual(hashlib.sha256(data).hexdigest(), digest,
                             "manifest hash mismatch for %s" % name)

    # -- positive (+) : version probes with no Python ---------------------

    def test_plus_version_probes_no_python(self) -> None:
        prefix = self.install_default("probes")
        bindir = prefix / "bin"
        cases = [
            ([str(bindir / "ghc"), "--numeric-version"],
             r"^\d+\.\d+\.\d+$"),
            ([str(bindir / "ghc-pkg"), "--numeric-version"],
             r"^\d+\.\d+\.\d+$"),
            ([str(bindir / "cabal"), "--numeric-version"],
             r"^\d+\.\d+\.\d+\.\d+$"),
            ([str(bindir / "haskell-language-server-wrapper"),
              "--numeric-version"],
             r"^\d+\.\d+\.\d+\.\d+$"),
            ([str(bindir / "haskell-language-server"),
              "--project-ghc-version"],
             r"^9\.14\.\d+$"),
        ]
        for argv, pattern in cases:
            proc = self.run_tool(argv, prefix)
            self.assertEqual(
                proc.returncode, 0,
                "%r: %s" % (argv, proc.stderr.decode("utf-8", "replace")))
            self.assertRegex(
                proc.stdout.decode("utf-8").strip(), pattern,
                "%r printed a non-matching version" % (argv,))
            self.assertEqual(proc.stderr, b"", "%r polluted stderr" % (argv,))
        health = self.run_tool([str(bindir / "ghcd"), "--health"], prefix)
        self.assertEqual(
            health.returncode, 0,
            "ghcd --health: %s" % health.stderr.decode("utf-8", "replace"))
        self.assertIn("ok", health.stdout.decode("utf-8").lower())
        self.assertEqual(health.stderr, b"")

    # -- positive (+) : live LSP over the hls symlink, no Python ---------

    def test_plus_hls_lsp_initialize_shutdown_no_python(self) -> None:
        prefix = self.install_default("lsp")
        proc = self.run_tool(
            [str(prefix / "bin" / "hls"), "--lsp"],
            prefix, payload=self.lsp_payload())
        self.assertEqual(
            proc.returncode, 0,
            "hls --lsp: %s" % proc.stderr.decode("utf-8", "replace")[-2000:])
        bodies = _unframe(proc.stdout)
        self.assertGreaterEqual(len(bodies), 2, "expected >= 2 LSP bodies")
        by_id = _responses_by_id(bodies)
        init = by_id.get(1)
        self.assertIsInstance(init, dict, "initialize (id 1) missing: %r" % (by_id,))
        self.assertIn("result", init)
        caps = init["result"].get("capabilities", {}) \
            if isinstance(init["result"], dict) else {}
        self.assertIn("hover", caps, "initialize lacks hover: %r" % (caps,))
        shutdown = by_id.get(2)
        self.assertIsInstance(shutdown, dict, "shutdown (id 2) missing")
        self.assertIsNone(shutdown.get("result"), "shutdown must ack null")

    # -- positive (+) : optional Java backend wiring ----------------------

    def test_plus_ghc_java_backend_forwarding_no_python(self) -> None:
        prefix = self.install_default("backend")
        if self.java_log.exists():
            self.java_log.unlink()
        proc = self.run_tool(
            [str(prefix / "bin" / "ghc"), "-c", "Foo.hs", "-o", "Foo.o"],
            prefix)
        self.assertEqual(
            proc.returncode, 0,
            "ghc -c: %s" % proc.stderr.decode("utf-8", "replace"))
        self.assertIn("-c Foo.hs -o Foo.o",
                      self.java_log.read_text(encoding="utf-8"))

    # -- positive (+) : zero-Python sources --------------------------------

    def test_plus_installer_and_wrappers_are_python_free(self) -> None:
        # INV-COMP-006 guards executable references: comment lines naming
        # the requirement are fine, code lines invoking python are not.
        sources = [INSTALLER] + [WRAPPER_SRC / n for n in
                                 ("ghc", "ghc-pkg", "cabal",
                                  "haskell-language-server-wrapper")]
        for src in sources:
            lines = src.read_text(encoding="utf-8").splitlines()
            code = "\n".join(
                line for line in lines if not line.lstrip().startswith("#"))
            self.assertNotRegex(
                code, r"(?i)python",
                "%s invokes python (INV-COMP-006)" % src.name,
            )
        self.assertEqual(
            INSTALLER.read_text(encoding="utf-8").splitlines()[0], "#!/bin/sh")

    # -- negative (-) ------------------------------------------------------

    def test_minus_missing_prefix_fails_closed(self) -> None:
        before = set(os.listdir(str(self.tmp)))
        proc = subprocess.run(
            [str(INSTALLER), "--ghcd", str(self.ghcd_bin)],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("prefix", proc.stderr.decode("utf-8", "replace").lower())
        self.assertEqual(set(os.listdir(str(self.tmp))), before,
                         "installer left junk behind without --prefix")

    def test_minus_missing_ghcd_flag_fails_closed(self) -> None:
        prefix = self.fresh_prefix("noghcd")
        proc = subprocess.run(
            [str(INSTALLER), "--prefix", str(prefix)],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("ghcd", proc.stderr.decode("utf-8", "replace").lower())
        self.assertFalse(prefix.exists(), "installer left junk without --ghcd")

    def test_minus_dangling_ghcd_path_fails_closed(self) -> None:
        prefix = self.fresh_prefix("dangling")
        proc = subprocess.run(
            [str(INSTALLER), "--prefix", str(prefix),
             "--ghcd", str(self.tmp / "does-not-exist-ghcd")],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn("ghcd", proc.stderr.decode("utf-8", "replace").lower())
        self.assertFalse(prefix.exists(),
                         "installer left junk with a dangling --ghcd")

    def test_minus_unknown_flag_fails_closed(self) -> None:
        prefix = self.fresh_prefix("bogus")
        proc = subprocess.run(
            [str(INSTALLER), "--prefix", str(prefix),
             "--ghcd", str(self.ghcd_bin), "--bogus-flag"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertTrue(proc.stderr.strip(), "expected a diagnostic on stderr")
        self.assertFalse(prefix.exists(),
                         "installer left junk after an unknown flag")

    # -- regression: reinstall idempotency ---------------------------------

    def test_regression_reinstall_is_idempotent(self) -> None:
        prefix = self.install_default("idempotent")
        bindir = prefix / "bin"
        manifest_before = (prefix / "install-manifest.txt").read_bytes()
        links_before = {n: os.readlink(str(bindir / n))
                        for n in EXPECTED_SYMLINKS}
        listing_before = sorted(
            p.name for p in bindir.iterdir()) + ["install-manifest.txt"]
        probes = [
            [str(bindir / "ghc"), "--numeric-version"],
            [str(bindir / "haskell-language-server-wrapper"),
             "--numeric-version"],
            [str(bindir / "hls"), "--project-ghc-version"],
        ]
        out_before = [self.run_tool(argv, prefix).stdout for argv in probes]
        # Re-install over the existing prefix.
        proc = self.run_install(
            prefix, extra=("--ghc-java", str(self.java_backend)))
        self.assertEqual(
            proc.returncode, 0,
            "reinstall failed:\n%s" % proc.stderr.decode("utf-8", "replace")[-2000:])
        self.assertEqual((prefix / "install-manifest.txt").read_bytes(),
                         manifest_before, "manifest changed across reinstall")
        for name in EXPECTED_SYMLINKS:
            link = bindir / name
            self.assertTrue(link.is_symlink(), "%s lost its symlink" % name)
            self.assertEqual(os.readlink(str(link)), links_before[name])
        listing_after = sorted(
            p.name for p in bindir.iterdir()) + ["install-manifest.txt"]
        self.assertEqual(listing_after, listing_before)
        for argv, stdout_before in zip(probes, out_before):
            proc = self.run_tool(argv, prefix)
            self.assertEqual(proc.returncode, 0)
            self.assertEqual(proc.stdout, stdout_before)


if __name__ == "__main__":
    unittest.main()
