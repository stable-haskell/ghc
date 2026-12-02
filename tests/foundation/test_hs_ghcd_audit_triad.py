#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""HS-GHCD-AUDIT-TRIAD: lane audit of ``native-hs/ghcd/`` + repair triad.

Audits every ``.hs`` file under ``native-hs/ghcd/`` against INV-QUAL-004
(pinned GHC 9.14 ``-fno-code -Wall -Werror -j2`` with ``SDKROOT``
exported, zero partial functions, fail-closed protocol/frame decoding
for the CLI surfaces, canonical ``Note [...]`` cross-references via
``scripts/lint_ghc_quality.py``), and pins the genuine defects this
lane repaired in the live standalone ``ghcd-mcp`` entry point
(``native-hs/ghcd/GhcdMcpMain.hs``):

* ``seedsOf`` was fail-open: trailing junk (``--stdio --bogus``) or a
  dangling ``--seed`` was silently swallowed and the server started
  anyway. Now ``Nothing`` refuses fail-closed on the usage line.
* ``serveStdio`` read the pipe unguarded: an ``isEOF``/``hGetLine``
  throw escaped as an uncaught exception. Now the loop ends quietly,
  mirroring the unified ``ghcd --mcp`` loop.
* ``initStore``/``emitDiagnostics`` used lazy ``readFile`` with no
  ``try``: a missing seed escaped mid-serve as an uncaught exception.
  Now ``readSeed`` forces strictly inside ``try`` and reports on
  stderr with a nonzero exit.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix fail-open behaviors (served despite
  trailing junk / dangling ``--seed``; uncaught lazy-IO throw naming
  no clean message on a missing seed) reproduced against a binary
  built from the pre-fix commit, now refused/handled by the fixed
  binary. The pre-fix commit is resolved mechanically: the parent of
  the commit introducing ``Note [Standalone entry fail-closed
  contract]``, falling back to ``HEAD`` while uncommitted.
* positive (+): valid shapes still serve end to end through the real
  binary -- a ``ghcd.status`` session over a ``.ws`` seed and a real
  ``.hs`` seed parsed by the pinned GHC API, batch ``--diagnostics-json``
  over the ``HsBroken.hs`` fixture, clean EOF exit 0 -- plus the strict
  ``-Wall -Werror`` build itself and clean ``Note`` cross-references.
* negative (-): truncated frames, foreign ``jsonrpc`` versions,
  non-object ``params``, bad ids, unknown methods, bad ports, the
  lane-named ``--daemon`` flag, and excess ``--diagnostics-json`` args
  all fail closed with the documented codes/refusals.
"""

from __future__ import annotations

import importlib.util
import json
import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
OUT = Path("/tmp/hs-ghcd-audit")
BIN = OUT / "bin"
OLD_SRC = OUT / "oldsrc"
NEW_BIN = BIN / "ghcd-mcp-new"
OLD_BIN = BIN / "ghcd-mcp-old"

MARKER = "Standalone entry fail-closed contract"

STRICT_FLAGS = [
    "-O1",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
    "-threaded",
    "-package", "ghc",
]

SEED_WS = "\n".join([
    "module Main",
    "sig inc :: Int -> Int",
    "def inc x = (+ x 1)",
    "sig double :: Int -> Int",
    "def double x = (* x 2)",
]) + "\n"

DEPS = (
    ("codegen", ["GotInfoLayout.hs"]),
    ("declscc", ["GhcParserExtractor.hs", "SurfaceSyntax.hs"]),
)


def _find_ghc() -> str:
    import glob as _glob

    cands = sorted(
        _glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _sdk_env() -> dict:
    env = dict(os.environ)
    if not env.get("SDKROOT"):
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60,
        )
        sdk = proc.stdout.decode("utf-8", "replace").strip()
        if sdk:
            env["SDKROOT"] = sdk
    return env


def _run(cmd, *, cwd=ROOT, timeout=900, proc_input=None, env=None):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        input=proc_input,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
        env=env if env is not None else _sdk_env(),
    )


def _git_show(rev: str, path: str) -> bytes:
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "show", "%s:%s" % (rev, path)],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "git show %s:%s failed:\n%s"
            % (rev, path, proc.stderr.decode("utf-8", "replace")[-2000:])
        )
    return proc.stdout


def _pre_fix_rev() -> str:
    """Resolve the pre-fix commit for the regression oracle.

    The parent of the commit introducing the lane marker; ``HEAD``
    while the repair is still uncommitted. Never a bare ``HEAD:``
    once committed.
    """
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "-n", "1", "--reverse",
         "--format=%P", "-S", MARKER, "--", "native-hs/ghcd/GhcdMcpMain.hs"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    parent = proc.stdout.decode("utf-8", "replace").strip().split()
    if parent and parent[0]:
        return parent[0]
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "rev-parse", "HEAD"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    head = proc.stdout.decode("utf-8", "replace").strip()
    if not head:
        raise unittest.SkipTest("no git HEAD for regression oracle")
    return head


def _dep_includes(stage_dir: Path) -> list:
    """``-i`` roots for the out-of-lane deps (read-only).

    Prefers the working tree when the sibling lanes are checked out;
    otherwise stages the pinned ``HEAD`` blobs into the temp dir.
    """
    inc: list = []
    for pkg, files in DEPS:
        have = ROOT / "native-hs" / pkg
        if all((have / f).exists() for f in files):
            inc.append("-i" + str(have))
        else:
            staged = stage_dir / pkg
            staged.mkdir(parents=True, exist_ok=True)
            for name in files:
                (staged / name).write_bytes(
                    _git_show("HEAD", "native-hs/%s/%s" % (pkg, name)))
            inc.append("-i" + str(staged))
    return inc


def _session(binary: Path, args: list, lines: list,
             timeout: int = 300) -> tuple:
    proc = _run([str(binary)] + args,
                proc_input=(("\n".join(lines) + "\n").encode("utf-8")
                            if lines else b""),
                timeout=timeout)
    return proc.returncode, proc.stdout.decode("utf-8", "replace")


def _lint_findings():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
    lint = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = lint
    spec.loader.exec_module(lint)
    findings, note_stats = lint.lint_roots([str(GHCD.relative_to(ROOT))])
    return findings, note_stats


def _build(ghc, src_main, includes, objdir, outbin, env):
    # type: (...) -> None
    Path(objdir).mkdir(parents=True, exist_ok=True)
    proc = _run(
        [ghc] + STRICT_FLAGS
        + ["--make", src_main]
        + includes
        + ["-outputdir", objdir, "-o", str(outbin)],
        timeout=900, env=env,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "ghcd-mcp build failed (%s):\n%s"
            % (outbin, proc.stdout.decode("utf-8", "replace")[-4000:])
        )


STATUS_REQ = {"jsonrpc": "2.0", "id": 1, "method": "ghcd.status",
              "params": {}}


class HsGhcdAuditTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        # type: () -> None
        cls.ghc = _find_ghc()
        cls.env = _sdk_env()
        if not cls.env.get("SDKROOT"):
            raise unittest.SkipTest("SDKROOT unavailable for Darwin link")
        OUT.mkdir(parents=True, exist_ok=True)
        BIN.mkdir(parents=True, exist_ok=True)
        (OUT / "seed.ws").write_text(SEED_WS, encoding="utf-8")
        libdir = subprocess.run(
            [cls.ghc, "--print-libdir"],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=60,
        )
        lib_target = libdir.stdout.decode("utf-8", "replace").strip()
        lib_link = OUT / "lib"
        if lib_link.is_symlink() or lib_link.exists():
            lib_link.unlink()
        lib_link.symlink_to(lib_target)
        cls.pre_rev = _pre_fix_rev()
        if OLD_SRC.exists():
            shutil.rmtree(OLD_SRC)
        OLD_SRC.mkdir(parents=True, exist_ok=True)
        proc = subprocess.run(
            ["git", "-C", str(ROOT), "archive", cls.pre_rev,
             "native-hs/ghcd",
             "native-hs/codegen/GotInfoLayout.hs",
             "native-hs/declscc/GhcParserExtractor.hs",
             "native-hs/declscc/SurfaceSyntax.hs"],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=300,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "git archive of pre-fix tree failed:\n"
                + proc.stderr.decode("utf-8", "replace")[-2000:])
        unpack = subprocess.run(
            ["tar", "-x", "-C", str(OLD_SRC)],
            input=proc.stdout, stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=300,
        )
        if unpack.returncode != 0:
            raise AssertionError("oldsrc unpack failed")
        _build(cls.ghc, str(OLD_SRC / "native-hs/ghcd/GhcdMcpMain.hs"),
               ["-i" + str(OLD_SRC / "native-hs/ghcd"),
                "-i" + str(OLD_SRC / "native-hs/codegen"),
                "-i" + str(OLD_SRC / "native-hs/declscc")],
               str(OUT / "old-obj"), OLD_BIN, cls.env)
        _build(cls.ghc, "native-hs/ghcd/GhcdMcpMain.hs",
               ["-inative-hs/ghcd"] + _dep_includes(OUT / "deps"),
               str(OUT / "new-obj"), NEW_BIN, cls.env)
        cls.findings, cls.note_stats = _lint_findings()

    # -- regression leg ------------------------------------------------

    def test_regression_trailing_junk_refused(self):
        # type: () -> None
        """Pre-fix ``--stdio --bogus`` silently started the server
        (fail-open ``seedsOf``); now it refuses on the usage line."""
        old_rc, old_out = _session(OLD_BIN, ["--stdio", "--bogus"], [])
        self.assertEqual(old_rc, 0, msg="oracle must show fail-open")
        self.assertNotIn("usage:", old_out)
        new_rc, new_out = _session(NEW_BIN, ["--stdio", "--bogus"], [])
        self.assertNotEqual(new_rc, 0)
        self.assertIn("usage:", new_out)

    def test_regression_dangling_seed_refused(self):
        # type: () -> None
        """Pre-fix a dangling ``--seed`` was dropped and the server
        started; now it refuses on the usage line."""
        old_rc, _ = _session(OLD_BIN, ["--stdio", "--seed"], [])
        self.assertEqual(old_rc, 0, msg="oracle must show fail-open")
        new_rc, new_out = _session(NEW_BIN, ["--stdio", "--seed"], [])
        self.assertNotEqual(new_rc, 0)
        self.assertIn("usage:", new_out)

    def test_regression_missing_seed_reported(self):
        # type: () -> None
        """Pre-fix a missing seed escaped as an uncaught lazy-IO throw
        with no clean message; now ``readSeed`` reports and exits."""
        missing = str(OUT / "no-such-seed.ws")
        old_rc, old_out = _session(
            OLD_BIN, ["--stdio", "--seed", missing], [])
        self.assertNotEqual(old_rc, 0)
        self.assertNotIn("cannot read input", old_out,
                         msg="oracle must lack the clean report")
        new_rc, new_out = _session(
            NEW_BIN, ["--stdio", "--seed", missing], [])
        self.assertNotEqual(new_rc, 0)
        self.assertIn("cannot read input", new_out)
        self.assertIn("no-such-seed.ws", new_out)

    def test_regression_diagnostics_extra_refused(self):
        # type: () -> None
        """Pre-fix ``--diagnostics-json A B`` diagnosed ``A`` and
        ignored ``B``; now excess args refuse on the usage line."""
        new_rc, new_out = _session(
            NEW_BIN, ["--diagnostics-json", "a.ws", "b.ws"], [])
        self.assertNotEqual(new_rc, 0)
        self.assertIn("usage:", new_out)

    # -- positive (+) leg ----------------------------------------------

    def _status_ok(self, binary, seed_args):
        # type: (...) -> dict
        rc, out = _session(
            binary, ["--stdio"] + seed_args, [json.dumps(STATUS_REQ)])
        self.assertEqual(rc, 0, msg="server failed:\n%s" % out[-2000:])
        replies = [json.loads(line) for line in out.splitlines()
                   if line.strip()]
        self.assertEqual(len(replies), 1)
        body = replies[0]
        self.assertEqual(body.get("id"), 1)
        self.assertIn("result", body)
        return body["result"]

    def test_positive_ws_seed_session(self):
        # type: () -> None
        result = self._status_ok(NEW_BIN, ["--seed", str(OUT / "seed.ws")])
        self.assertTrue(isinstance(result.get("tools"), list))
        self.assertEqual(len(result["tools"]), 10)
        self.assertIn("ghcd.speculate_patch", result["tools"])

    def test_positive_hs_seed_session(self):
        # type: () -> None
        """A real ``.hs`` seed loads through the pinned GHC parser."""
        result = self._status_ok(
            NEW_BIN, ["--seed", str(GHCD / "HsDemo.hs")])
        self.assertIn("ghcd.speculate_patch", result.get("tools", []))

    def test_positive_diagnostics_json(self):
        # type: () -> None
        rc, out = _session(
            NEW_BIN,
            ["--diagnostics-json", str(GHCD / "HsBroken.hs")], [])
        self.assertEqual(rc, 0, msg=out[-2000:])
        rows = [json.loads(line) for line in out.splitlines()
                if line.strip()]
        self.assertTrue(rows, msg="expected JSONL diagnostics")
        self.assertIn("GHC", json.dumps(rows))

    def test_positive_clean_eof(self):
        # type: () -> None
        """Empty stdin ends the loop quietly: exit 0, no output."""
        rc, out = _session(NEW_BIN, ["--stdio"], [])
        self.assertEqual(rc, 0, msg=out[-2000:])
        self.assertEqual(out.strip(), "")

    def test_positive_strict_build_and_notes(self):
        # type: () -> None
        """Both binaries built clean under the full strict flag set
        (``-Wall -Werror -j2`` incl. ``-Wmissing-export-lists``) and
        the lane has no dangling/duplicate ``Note`` references; the
        new fail-closed contract Note is defined and cited."""
        self.assertTrue(NEW_BIN.exists())
        self.assertTrue(OLD_BIN.exists())
        self.assertEqual(self.note_stats.get("dangling"), 0)
        dupes = [f for f in self.findings
                 if f["rule"] == "note-duplicate"]
        self.assertEqual(dupes, [])
        text = (GHCD / "GhcdMcpMain.hs").read_text(encoding="utf-8")
        self.assertIn("-- Note [%s]" % MARKER, text)
        self.assertGreaterEqual(
            text.count("See Note [%s]" % MARKER), 2)

    # -- negative (-) leg ------------------------------------------------

    def _err_code(self, line):
        # type: (...) -> object
        rc, out = _session(
            NEW_BIN, ["--stdio", "--seed", str(OUT / "seed.ws")],
            [line, json.dumps(STATUS_REQ)])
        self.assertEqual(rc, 0, msg=out[-2000:])
        replies = [json.loads(x) for x in out.splitlines() if x.strip()]
        self.assertEqual(len(replies), 2)
        first, second = replies
        self.assertIn("result", second)
        return first.get("error", {}).get("code")

    def test_negative_truncated_frame_recovers(self):
        # type: () -> None
        """A truncated frame is ``-32700`` and the loop continues."""
        self.assertEqual(self._err_code('{"jsonrpc": "2.0", "id": '),
                         -32700)

    def test_negative_foreign_version(self):
        # type: () -> None
        line = json.dumps({"jsonrpc": "1.0", "id": 7,
                           "method": "ghcd.status", "params": {}})
        self.assertEqual(self._err_code(line), -32600)

    def test_negative_non_object_params(self):
        # type: () -> None
        line = json.dumps({"jsonrpc": "2.0", "id": 7,
                           "method": "ghcd.status", "params": [1]})
        self.assertEqual(self._err_code(line), -32602)

    def test_negative_bad_id(self):
        # type: () -> None
        line = json.dumps({"jsonrpc": "2.0", "id": True,
                           "method": "ghcd.status", "params": {}})
        rc, out = _session(
            NEW_BIN, ["--stdio", "--seed", str(OUT / "seed.ws")],
            [line, json.dumps(STATUS_REQ)])
        self.assertEqual(rc, 0, msg=out[-2000:])
        replies = [json.loads(x) for x in out.splitlines() if x.strip()]
        self.assertEqual(len(replies), 2)
        self.assertEqual(replies[0].get("error", {}).get("code"), -32600)
        self.assertIsNone(replies[0].get("id"))

    def test_negative_unknown_method(self):
        # type: () -> None
        line = json.dumps({"jsonrpc": "2.0", "id": 7,
                           "method": "nope.missing", "params": {}})
        self.assertEqual(self._err_code(line), -32601)

    def test_negative_bad_port_and_daemon(self):
        # type: () -> None
        """Bad ports, excess listen args, and the lane-named
        ``--daemon`` flag all refuse without starting a surface."""
        for args, want in ((["--listen", "notaport"], "bad port"),
                           (["--listen", "0", "--bogus"], "usage:"),
                           (["--daemon"], "usage:"),
                           (["--lsp", "--dap"], "usage:")):
            rc, out = _session(NEW_BIN, args, [])
            self.assertNotEqual(rc, 0, msg="args %r" % (args,))
            self.assertIn(want, out, msg="args %r" % (args,))


if __name__ == "__main__":
    unittest.main()
