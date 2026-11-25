# SPDX-License-Identifier: Apache-2.0
"""Unit and live-repo tests for the GHC quality linter (INV-QUAL-004).

Covers partial-Prelude detection (comments/strings/qualified forms never
count), the ``lint:allow-partial`` pragma, baseline suppression, catch-all
``_ ->`` auditing with ``--strict-paths``, strict-flags auditing of
``.cabal``/``Makefile``, bidirectional ``Note [Title]`` cross-references,
``--check``/``--report``/``--json`` behavior, and a live run against the
current checkout.
"""

import importlib.util
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    import sys as _sys

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    _sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def write_tree(root: Path, files: dict) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def scan_tree(files: dict):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        write_tree(root, files)
        return lint.lint_roots([root])


def partials_of(files: dict):
    findings, _ = scan_tree(files)
    return [f for f in findings if f["rule"] == "partial"]


class PartialDetectionTest(unittest.TestCase):
    def test_each_partial_name_is_flagged(self):
        found = partials_of(
            {
                "A.hs": (
                    "a xs = head xs\n"
                    "b xs = tail xs\n"
                    "c ws = init ws\n"
                    "d ws = last ws\n"
                    "e m = fromJust m\n"
                    "f s = read s\n"
                    "g xs = xs !! 0\n"
                )
            }
        )
        names = sorted(f["name"] for f in found)
        self.assertEqual(
            names, ["!!", "fromJust", "head", "init", "last", "read", "tail"]
        )

    def test_line_numbers_are_exact(self):
        found = partials_of({"A.hs": "ok = 1\nbad xs = head xs\n"})
        self.assertEqual(len(found), 1)
        self.assertEqual(found[0]["line"], 2)
        self.assertEqual(found[0]["name"], "head")

    def test_comments_do_not_count(self):
        found = partials_of(
            {"A.hs": "-- head tail last\nok = 1\n{- tail\nlast -}\n"}
        )
        self.assertEqual(found, [])

    def test_strings_and_chars_do_not_count(self):
        found = partials_of(
            {
                "A.hs": (
                    'a = "head tail last read !!"\n'
                    "b = 'x'\n"
                    "c = \"fromJust\"\n"
                )
            }
        )
        self.assertEqual(found, [])

    def test_qualified_uses_are_ignored(self):
        found = partials_of(
            {
                "A.hs": (
                    "import qualified Data.Text as T\n"
                    "a xs = T.head xs\n"
                    "b xs = Data.List.tail xs\n"
                )
            }
        )
        self.assertEqual(found, [])

    def test_word_boundaries_are_respected(self):
        found = partials_of(
            {
                "A.hs": (
                    "already = 1\n"
                    "reader s = s\n"
                    "myhead xs = xs\n"
                    "heads = 2\n"
                    "r = read' x\n"
                    "t = threaded\n"
                )
            }
        )
        self.assertEqual(found, [])


class PragmaTest(unittest.TestCase):
    def test_selective_pragma_suppresses_listed_name(self):
        found = partials_of(
            {"A.hs": "a y = head y  -- lint:allow-partial(head)\n"}
        )
        self.assertEqual(found, [])

    def test_selective_pragma_keeps_other_names(self):
        found = partials_of(
            {"A.hs": "a y = tail y  -- lint:allow-partial(head)\n"}
        )
        self.assertEqual([f["name"] for f in found], ["tail"])

    def test_reason_pragma_suppresses_line(self):
        found = partials_of(
            {"A.hs": "a y = head y  -- lint:allow-partial(legacy core loop)\n"}
        )
        self.assertEqual(found, [])

    def test_pragma_without_parens_suppresses_line(self):
        found = partials_of({"A.hs": "a y = last y  -- lint:allow-partial\n"})
        self.assertEqual(found, [])


class BaselineTest(unittest.TestCase):
    def test_baseline_suppresses_by_path_and_name(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"old/Legacy.hs": "a y = head y\nb y = tail y\n"})
            base = root / "base.json"
            base.write_text(
                json.dumps({"suppress": [{"path": "old/Legacy.hs", "name": "head"}]})
            )
            findings, _ = lint.lint_roots(
                [root], baseline=lint.load_baseline(base)
            )
            partials = [f for f in findings if f["rule"] == "partial"]
            self.assertEqual([f["name"] for f in partials], ["tail"])

    def test_baseline_matches_rule_and_line(self):
        entry = {"path": "A.hs", "line": 2, "rule": "catchall", "name": "_ ->"}
        self.assertTrue(
            lint.baseline_covers(
                entry,
                {"path": "x/A.hs", "line": 2, "rule": "catchall", "name": "_ ->"},
            )
        )
        self.assertFalse(
            lint.baseline_covers(
                entry,
                {"path": "x/A.hs", "line": 3, "rule": "catchall", "name": "_ ->"},
            )
        )


class CatchallTest(unittest.TestCase):
    def test_catchall_reports_exact_location(self):
        findings, _ = scan_tree(
            {"A.hs": "f x = case x of\n  Just y -> y\n  _ -> 0\n"}
        )
        catches = [f for f in findings if f["rule"] == "catchall"]
        self.assertEqual(len(catches), 1)
        self.assertEqual((catches[0]["line"], catches[0]["name"]), (3, "_ ->"))

    def test_underscore_prefix_and_comments_do_not_count(self):
        findings, _ = scan_tree(
            {"A.hs": "k _x = 1\n-- _ ->\ns = \"_ ->\"\n"}
        )
        self.assertEqual([f for f in findings if f["rule"] == "catchall"], [])

    def test_strict_paths_scopes_catchalls(self):
        files = {
            "new/Mod.hs": "f x = case x of\n  _ -> 1\n",
            "old/Mod.hs": "g x = case x of\n  _ -> 2\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            scoped, _ = lint.lint_roots([root], strict_paths=["new/"])
            paths = {f["path"] for f in scoped if f["rule"] == "catchall"}
            self.assertTrue(all("new/" in p for p in paths))
            self.assertEqual(len(paths), 1)


class FlagsAuditTest(unittest.TestCase):
    def test_clean_cabal_passes(self):
        opts = " ".join(lint.REQUIRED_FLAGS)
        findings, _ = scan_tree(
            {"T.cabal": "library\n  ghc-options: %s\n" % opts}
        )
        self.assertEqual([f for f in findings if f["rule"] == "flags"], [])

    def test_cabal_missing_flags_are_named(self):
        findings, _ = scan_tree(
            {"T.cabal": "library\n  ghc-options: -O1 -Wall -Werror\n"}
        )
        missing = {f["name"] for f in findings if f["rule"] == "flags"}
        self.assertIn("-Wcompat", missing)
        self.assertIn("-Wincomplete-uni-patterns", missing)
        self.assertNotIn("-Wall", missing)

    def test_cabal_without_options_is_flagged(self):
        findings, _ = scan_tree({"T.cabal": "library\n  buildable: True\n"})
        self.assertTrue(
            any(
                f["rule"] == "flags" and f["name"] == "no-ghc-options"
                for f in findings
            )
        )

    def test_makefile_ghc_command_is_audited(self):
        findings, _ = scan_tree(
            {
                "Makefile": (
                    "build:\n"
                    '\ttimeout 300 "$(PINNED_GHC)" --make -O1 -Wall -Werror Main.hs\n'
                )
            }
        )
        missing = {f["name"] for f in findings if f["rule"] == "flags"}
        self.assertIn("-Wcompat", missing)

    def test_makefile_non_ghc_lines_ignored(self):
        findings, _ = scan_tree({"Makefile": "help:\n\t@echo hello\n"})
        self.assertEqual(findings, [])


class NotesTest(unittest.TestCase):
    def test_definition_and_reference_resolve(self):
        findings, stats = scan_tree(
            {"A.hs": "-- Note [Alpha]\n-- See Note [Alpha]\n"}
        )
        self.assertEqual(
            [f for f in findings if f["rule"].startswith("note")], []
        )
        self.assertEqual(stats["definitions"], 1)
        self.assertEqual(stats["references"], 1)

    def test_dangling_reference_is_flagged(self):
        findings, stats = scan_tree({"A.hs": "-- See Note [Ghost]\n"})
        dangling = [f for f in findings if f["rule"] == "note-dangling"]
        self.assertEqual(len(dangling), 1)
        self.assertEqual(dangling[0]["name"], "Ghost")
        self.assertEqual(stats["dangling"], 1)

    def test_cross_file_resolution(self):
        findings, _ = scan_tree(
            {
                "A.hs": "-- Note [Shared]\n",
                "B.java": "// See Note [Shared]\n",
            }
        )
        self.assertEqual(
            [f for f in findings if f["rule"] == "note-dangling"], []
        )

    def test_see_note_in_module_target_parsed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(
                root,
                {
                    "A.hs": "-- Note [Shared]\n",
                    "B.hs": "-- See Note [Shared] in A\n",
                },
            )
            defs, refs = lint.scan_notes(root / "B.hs", "B.hs", ".hs")
            self.assertEqual(refs[0]["target"], "A")
            findings, _ = lint.lint_roots([root])
            self.assertEqual(
                [f for f in findings if f["rule"] == "note-dangling"], []
            )

    def test_see_note_is_not_a_definition(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"A.hs": "-- See Note [Only]\n"})
            defs, refs = lint.scan_notes(root / "A.hs", "A.hs", ".hs")
            self.assertEqual(defs, [])
            self.assertEqual(len(refs), 1)

    def test_duplicate_definition_same_file(self):
        findings, _ = scan_tree(
            {"A.hs": "-- Note [Dup]\n-- Note [Dup]\n"}
        )
        dups = [f for f in findings if f["rule"] == "note-duplicate"]
        self.assertEqual(len(dups), 1)
        self.assertEqual(dups[0]["name"], "Dup")

    def test_same_title_across_files_is_fine(self):
        findings, _ = scan_tree(
            {"A.hs": "-- Note [Shared]\n", "B.hs": "-- Note [Shared]\n"}
        )
        self.assertEqual(
            [f for f in findings if f["rule"] == "note-duplicate"], []
        )

    def test_java_block_comment_styles(self):
        findings, stats = scan_tree(
            {
                "B.java": (
                    "/* Note [Block]\n"
                    " * See Note [Block]\n"
                    " */\n"
                    "public class B {}\n"
                )
            }
        )
        self.assertEqual(
            [f for f in findings if f["rule"].startswith("note")], []
        )
        self.assertEqual(stats["definitions"], 1)

    def test_java_string_does_not_count(self):
        findings, _ = scan_tree(
            {"B.java": 'String s = "See Note [Ghost]";\n'}
        )
        self.assertEqual(
            [f for f in findings if f["rule"].startswith("note")], []
        )


class CheckModeTest(unittest.TestCase):
    def _run(self, files, args):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            cmd = [sys.executable, str(SCRIPTS / "lint_ghc_quality.py"), str(root)]
            cmd.extend(args)
            return subprocess.run(cmd, capture_output=True, text=True, timeout=120)

    def test_check_fails_on_violation(self):
        proc = self._run({"A.hs": "a y = head y\n"}, ["--check"])
        self.assertEqual(proc.returncode, 1)

    def test_check_passes_on_clean_tree(self):
        proc = self._run(
            {
                "A.hs": "-- Note [Clean]\n-- See Note [Clean]\nok = 1\n",
                "T.cabal": "library\n  ghc-options: %s\n"
                % " ".join(lint.REQUIRED_FLAGS),
            },
            ["--check"],
        )
        self.assertEqual(proc.returncode, 0)

    def test_report_and_json_artifacts(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"A.hs": "a y = head y\n"})
            report = Path(tmp) / "r.md"
            payload = Path(tmp) / "o.json"
            proc = self._run(
                {},
                [],
            )
            self.assertEqual(proc.returncode, 0)
            cmd = [
                sys.executable,
                str(SCRIPTS / "lint_ghc_quality.py"),
                str(root),
                "--report",
                str(report),
                "--json",
                str(payload),
            ]
            proc = subprocess.run(cmd, capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0)
            text = report.read_text(encoding="utf-8")
            self.assertIn("## Summary", text)
            self.assertIn("## Note graph stats", text)
            self.assertIn("Top offender", text)
            data = json.loads(payload.read_text(encoding="utf-8"))
            self.assertIn("findings", data)
            self.assertIn("summary", data)
            self.assertIn("notes", data)
            self.assertEqual(data["summary"]["by_rule"].get("partial"), 1)

    @unittest.skipUnless(shutil.which("git"), "git not available")
    def test_since_limits_check_scope(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            env = dict(
                __import__("os").environ,
                GIT_CONFIG_NOSYSTEM="1",
                HOME=tmp,
            )
            subprocess.run(["git", "init", "-q", str(root)], check=True, env=env,
                           timeout=60)
            subprocess.run(
                ["git", "-C", str(root), "-c", "user.email=t@t",
                 "-c", "user.name=t", "commit", "-q", "--allow-empty",
                 "-m", "base"],
                check=True,
                env=env,
                timeout=60,
            )
            write_tree(root, {"A.hs": "a y = head y\n"})
            cmd = [
                sys.executable,
                str(SCRIPTS / "lint_ghc_quality.py"),
                str(root),
                "--check",
                "--since",
                "HEAD",
            ]
            proc = subprocess.run(
                cmd, capture_output=True, text=True, timeout=120, env=env
            )
            self.assertEqual(proc.returncode, 1)


class LiveRepoTest(unittest.TestCase):
    def test_live_repo_run_produces_valid_json(self):
        with tempfile.TemporaryDirectory() as tmp:
            payload = Path(tmp) / "live.json"
            report = Path(tmp) / "live.md"
            proc = subprocess.run(
                [
                    sys.executable,
                    str(SCRIPTS / "lint_ghc_quality.py"),
                    str(REPO),
                    "--json",
                    str(payload),
                    "--report",
                    str(report),
                ],
                capture_output=True,
                text=True,
                timeout=600,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            data = json.loads(payload.read_text(encoding="utf-8"))
            self.assertIn("findings", data)
            self.assertIn("notes", data)
            for key in ("partial", "catchall", "flags"):
                self.assertIn(key, data["summary"]["by_rule"])
            for stat in ("definitions", "references", "titles", "dangling"):
                self.assertIsInstance(data["notes"][stat], int)
            text = report.read_text(encoding="utf-8")
            for section in (
                "## Summary",
                "## Top offender files",
                "## Top partial functions",
                "## Note graph stats",
            ):
                self.assertIn(section, text)


if __name__ == "__main__":
    unittest.main()
