# SPDX-License-Identifier: Apache-2.0
"""Triad for temurin-jar mode (w263c-01): live jar compiler, else honest BLOCKED.

``--jar-compiler`` / ``LINUX9_JAR_COMPILER`` / ``.build/install/bin/
jvm-unknown-java25-ghc`` resolves a real ghc-style JVM driver; Wave 1
tools compile to ``.jar`` and run via ``java -jar`` (``--version`` +
e2e), stdout compared byte-identically against ``stock``
(INV-TEST-004). Absent driver -> ``BLOCKED_JVM_COMPILER`` only.
Receipts carry the real ``git rev-parse HEAD`` SHA (``commit_sha``).
"""
from __future__ import annotations
import hashlib, json, os, re, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import run_flagship_tools_real as M  # noqa: E402
SHA = "a" * 64
COMPILER_SH = ("#!/bin/sh\nout='';prev=''\nfor a in \"$@\";do\n"
               "case \"$prev\" in -o)out=\"$a\";;esac;prev=\"$a\";done\n"
               "printf 'jar-bytes\\n' >\"$out\"\n")
def _tool_body(version: str) -> str:
    return ("for a in \"$@\";do [ \"$a\" = --version ] && "
            f"{{ printf '{version}\\n'; exit 0; }};done\n"
            "out='';prev=''\nfor a in \"$@\";do\n"
            "case \"$prev\" in -o)out=\"$a\";;esac\n"
            "case \"$a\" in -o?*)out=${a#-o};;esac;prev=\"$a\";done\n"
            "printf -- '-- Alex lexer generated\\nalexScanTokens t\\n' >\"$out\"\n"
            "printf 'generated ok\\n'\n")
def _exe(p: Path, text: str) -> Path:
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8"); p.chmod(0o755); return p
class Base(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.jarcomp = _exe(self.root / "jvm-unknown-java25-ghc", COMPILER_SH)
        self.java = _exe(self.root / "javacmd",
                         "#!/bin/sh\nshift 2\n" + _tool_body("alex version 3.5.4.0"))
        self.src = self.root / "src"; (self.src / "src").mkdir(parents=True)
        (self.src / "src" / "Main.hs").write_text("module Main where\n", encoding="utf-8")
        (self.src / "data").mkdir()
    def _jar_rec(self) -> dict:
        rec, problems = M._build_and_test_jar(
            name="alex", src=self.src, lib_src=None,
            jar_compiler=self.jarcomp, jar_version="jvm-unknown-java25-ghc 9.14",
            java=str(self.java), work=self.root / "jarwork", path="/usr/bin:/bin")
        self.assertEqual(problems, []); return rec
    def _entry(self, jar_rec: dict, stock_version: str) -> dict:
        stock = _exe(self.root / "work-alex-stock" / "alex",
                     "#!/bin/sh\n" + _tool_body(stock_version))
        _ = stock
        return {"variants": {"stock": {"status": "BUILT"}, "temurin-jar": jar_rec}}
class Positive(Base):
    def test_resolve_precedence(self) -> None:
        with mock.patch.dict(os.environ, {M.JAR_COMPILER_ENV: str(self.java)}):
            self.assertEqual(M._resolve_jar_compiler(str(self.jarcomp)), self.jarcomp)
            self.assertEqual(M._resolve_jar_compiler(), self.java)
        in_tree = _exe(self.root / ".build/install/bin/jvm-unknown-java25-ghc", COMPILER_SH)
        with mock.patch.dict(os.environ, {M.JAR_COMPILER_ENV: ""}), \
                mock.patch.object(M, "ROOT", self.root), \
                mock.patch("shutil.which", return_value=None):
            self.assertEqual(M._resolve_jar_compiler(), in_tree)
    def test_jar_build_and_stock_match(self) -> None:
        rec = self._jar_rec()
        self.assertEqual(rec["status"], "BUILT"); self.assertTrue(rec["binary"]["jar"])
        self.assertEqual(rec["version"]["command"][:2], [str(self.java), "-jar"])
        e2e = rec["wave1_e2e"]
        self.assertEqual(e2e["command"][:3], [str(self.java), "-jar", str(self.root / "jarwork/alex.jar")])
        self.assertEqual(e2e["binary"], str(self.root / "jarwork/alex.jar"))
        self.assertEqual(sorted(e2e), ["binary", "binary_sha256", "command", "exit_code",
            "input_bytes", "input_file", "input_origin", "input_sha256", "output_bytes",
            "output_file", "output_sha256", "stdout_bytes", "stdout_sha256", "timed_out",
            "tool", "wall_seconds"])
        entry = self._entry(rec, "alex version 3.5.4.0"); problems: list[str] = []
        M._apply_jar_stock_comparison(name="alex", entry=entry, src=self.src,
            scratch=self.root, path="/usr/bin:/bin", problems=problems)
        self.assertEqual(problems, []); self.assertEqual(rec["status"], "BUILT")
        self.assertEqual(rec["stock_comparison"]["status"], "MATCH")
        self.assertTrue(rec["stock_comparison"]["version_stdout_match"])
        self.assertTrue(rec["stock_comparison"]["e2e_stdout_match"])
    def test_ingest_and_commit_sha(self) -> None:
        rec = self._jar_rec()
        doc = {"schema": M.SCHEMA, "tool": M.TOOL, "overall": "pass",
               "host": {"name": "local", "platform": "darwin", "machine": "arm64",
                        "store_dir": "/nix/store"}, "commit_sha": M._git_head_sha(),
               "tools": {"alex": {"name": "alex", "package": "alex", "version": "3.5.4.0",
                "kind": "real-upstream-build",
                "source": {"status": "VERIFIED", "sha256": SHA, "provenance": "pinned-nix"},
                "variants": {"temurin-jar": rec}}},
               "variants": [{"key": "temurin-jar", "label": "t", "description": "d"}]}
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(problems, []); self.assertIn("wave1-e2e alex", entries["alex"]["temurin-jar"]["cli_probe"])
        head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=ROOT,
                              capture_output=True, text=True).stdout.strip()
        self.assertEqual(M._git_head_sha(), head)
        self.assertTrue(re.fullmatch(r"[0-9a-f]{40,64}", head))
        self.assertNotIn("commit_sha malformed", str(M.validate_receipt(doc)))
class Negative(Base):
    def test_unresolvable_and_absent(self) -> None:
        with self.assertRaises(SystemExit):
            M._resolve_jar_compiler("/no/such/jvm-unknown-java25-ghc")
        with mock.patch.dict(os.environ, {M.JAR_COMPILER_ENV: "/no/such/x"}):
            with self.assertRaises(SystemExit):
                M._resolve_jar_compiler()
        with mock.patch.dict(os.environ, {M.JAR_COMPILER_ENV: ""}), \
                mock.patch.object(M, "ROOT", self.root / "empty"), \
                mock.patch("shutil.which", return_value=None):
            self.assertIsNone(M._resolve_jar_compiler())
    def test_blocked_record_and_failed_build(self) -> None:
        blocked = M._blocked_jvm("/usr/bin/java", "openjdk 25")
        self.assertEqual(blocked["status"], "BLOCKED_JVM_COMPILER")
        self.assertIn("genuinely", blocked["reason"])
        self.assertTrue(any(".build/install/bin" in p for p in blocked["jar_compiler_attempted"]))
        bad = _exe(self.root / "badcomp", "#!/bin/sh\nexit 3\n")
        rec, problems = M._build_and_test_jar(name="alex", src=self.src, lib_src=None,
            jar_compiler=bad, jar_version="v", java=str(self.java),
            work=self.root / "badwork", path="/usr/bin:/bin")
        self.assertEqual(rec["status"], "BUILD_FAILED"); self.assertIsNone(rec["binary"])
        self.assertTrue(any("jar build failed" in p for p in problems))
    def test_stock_mismatch_and_nonjar_ingest_refused(self) -> None:
        rec = self._jar_rec(); entry = self._entry(rec, "alex version 9.9.9")
        problems: list[str] = []
        M._apply_jar_stock_comparison(name="alex", entry=entry, src=self.src,
            scratch=self.root, path="/usr/bin:/bin", problems=problems)
        self.assertEqual(rec["status"], "BUILD_FAILED")
        self.assertEqual(rec["stock_comparison"]["status"], "MISMATCH")
        self.assertTrue(any("INV-TEST-004" in p for p in problems))
        rec2 = self._jar_rec(); rec2["compiler"] = {"path": "/opt/homebrew/bin/ghc", "version": "v"}
        doc = {"schema": M.SCHEMA, "tool": M.TOOL, "overall": "pass",
               "host": {"name": "local"}, "tools": {"alex": {"name": "alex", "package": "alex",
                "version": "3.5.4.0", "source": {"status": "VERIFIED", "sha256": SHA},
                "variants": {"temurin-jar": rec2}}}}
        entries, iproblems = M.build_ingest_entries(doc)
        self.assertEqual(entries, {}); self.assertTrue(any("non-store" in p for p in iproblems))
class Regression(Base):
    def test_ghc_override_still_refuses_jar_and_sha_validation(self) -> None:
        with self.assertRaises(SystemExit):
            M._apply_ghc_override(("temurin-jar",), "/nix/store/x/bin/ghc")
        self.assertEqual(M._validate_wave1_e2e(self._jar_rec() | {}), [])
        bad = {"schema": M.SCHEMA, "tool": M.TOOL, "commit_sha": "xyz", "tools": {}}
        self.assertTrue(any("commit_sha malformed" in p for p in M.validate_receipt(bad)))
        text = (ROOT / "scripts/run_flagship_tools_real.py").read_text(encoding="utf-8")
        self.assertNotIn("git log -S", text); self.assertIn("rev-parse", text)
if __name__ == "__main__":
    unittest.main()
