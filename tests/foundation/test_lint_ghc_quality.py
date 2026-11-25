# SPDX-License-Identifier: Apache-2.0
"""Unit and live-repo tests for the GHC quality linter (INV-QUAL-004).

Covers partial-Prelude detection (comments/strings/qualified forms never
count), the ``lint:allow-partial`` pragma, baseline suppression, catch-all
``_ ->`` auditing with ``--strict-paths``, strict-flags auditing of
``.cabal``/``Makefile``, bidirectional ``Note [Title]`` cross-references,
``--check``/``--report``/``--json`` behavior, the INV-QUAL-007 defect-fix
``+`` / ``-`` / regression triad gate over real temporary git repos, and
a live run against the current checkout.
"""

import importlib.util
import json
import os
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


TRIAD_FULL = (
    "# regression repro for issue #42 (bug P0005-0007, INV-QUAL-007)\n"
    "# positive: valid boundary corpus behavior (+)\n"
    "# negative: reject corrupt invalid adversarial malformed race input (-)\n"
)

TRIAD_NO_REGRESSION = (
    "# positive: valid boundary corpus behavior (+)\n"
    "# negative: rejected corrupt adversarial malformed input (-)\n"
)

TRIAD_NO_POSITIVE = (
    "# regression repro for issue #42 (bug P0005-0007, INV-QUAL-007)\n"
    "# negative: rejected corrupt invalid adversarial malformed race (-)\n"
)

TRIAD_NO_NEGATIVE = (
    "# regression repro for issue #42 (bug P0005-0007, INV-QUAL-007)\n"
    "# positive: valid boundary corpus behavior (+)\n"
)

TRIAD_PROD = "public class Fix {}\n"


def _triad_env(home):
    env = dict(os.environ)
    env["GIT_CONFIG_NOSYSTEM"] = "1"
    env["HOME"] = str(home)
    env["GIT_AUTHOR_NAME"] = "t"
    env["GIT_AUTHOR_EMAIL"] = "t@t"
    env["GIT_COMMITTER_NAME"] = "t"
    env["GIT_COMMITTER_EMAIL"] = "t@t"
    return env


def _init_repo(root, env):
    subprocess.run(["git", "init", "-q", str(root)], check=True, env=env,
                   timeout=60)
    subprocess.run(
        ["git", "-C", str(root), "config", "user.email", "t@t"],
        check=True, env=env, timeout=60,
    )
    subprocess.run(
        ["git", "-C", str(root), "config", "user.name", "t"],
        check=True, env=env, timeout=60,
    )


def _commit(repo, env, files, message):
    for rel, content in files.items():
        path = repo / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    subprocess.run(["git", "-C", str(repo), "add", "-A"], check=True,
                   env=env, timeout=60)
    subprocess.run(["git", "-C", str(repo), "commit", "-qm", message],
                   check=True, env=env, timeout=60)
    proc = subprocess.run(
        ["git", "-C", str(repo), "rev-parse", "HEAD"],
        check=True, capture_output=True, text=True, env=env, timeout=60,
    )
    return proc.stdout.strip()


def _run_triad(repo, env, args):
    cmd = [sys.executable, str(SCRIPTS / "lint_ghc_quality.py")] + args
    return subprocess.run(cmd, capture_output=True, text=True, timeout=120,
                          cwd=str(repo), env=env)


class TriadClassificationTest(unittest.TestCase):
    def test_fix_subject_with_production_file_is_fix(self):
        self.assertTrue(
            lint.is_fix_commit("fix: repair emitter", ["jvm/Fix.java"])
        )
        self.assertTrue(
            lint.is_fix_commit("bugfix: null guard", ["native-hs/X.hs"])
        )
        self.assertTrue(
            lint.is_fix_commit("hotfix: crash loop", ["scripts/build.sh"])
        )
        self.assertTrue(
            lint.is_fix_commit("perf(fix): slow path", ["jvm/Fix.java"])
        )
        self.assertTrue(
            lint.is_fix_commit("remediate audit finding", ["jvm/Fix.java"])
        )
        self.assertTrue(
            lint.is_fix_commit("audit fix for loader", ["scripts/x.py"])
        )

    def test_docs_feat_and_prose_pass_cleanly(self):
        self.assertFalse(
            lint.is_fix_commit("docs(api): update guide", ["docs/g.md"])
        )
        self.assertFalse(
            lint.is_fix_commit("feat(parser): new syntax", ["jvm/Parser.java"])
        )
        self.assertFalse(
            lint.is_fix_commit("fix: typo in guide", ["docs/guide.md"])
        )
        self.assertFalse(
            lint.is_fix_commit("fix: docs refresh", ["README.md"])
        )

    def test_require_triad_forces_every_commit(self):
        self.assertTrue(
            lint.is_fix_commit(
                "docs(api): update guide", ["docs/g.md"], require_triad=True
            )
        )

    def test_invalid_does_not_count_as_valid(self):
        legs = lint.check_triad_legs("reject invalid input")
        self.assertTrue(legs["negative"])
        self.assertFalse(legs["positive"])

    def test_test_path_shapes(self):
        self.assertTrue(lint.is_test_path("tests/anything.txt"))
        self.assertTrue(lint.is_test_path("src/FooCheck.hs"))
        self.assertTrue(lint.is_test_path("src/FooCheck.java"))
        self.assertTrue(lint.is_test_path("src/FooTest.java"))
        self.assertTrue(lint.is_test_path("tests/test_x.py"))
        self.assertFalse(lint.is_test_path("jvm/Fix.java"))
        self.assertFalse(lint.is_test_path("tests_notes.md"))


@unittest.skipUnless(shutil.which("git"), "git not available")
class FixTriadGateTest(unittest.TestCase):
    def _repo(self, tmp):
        repo = Path(tmp)
        env = _triad_env(repo)
        _init_repo(repo, env)
        return repo, env

    def test_complete_triad_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            sha = _commit(
                repo, env,
                {"jvm/Fix.java": TRIAD_PROD,
                 "tests/test_fix.py": TRIAD_FULL},
                "fix: repair emitter crash",
            )
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn(sha, proc.stdout)
            self.assertIn("PASS", proc.stdout)

    def test_missing_regression_fails(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            sha = _commit(
                repo, env,
                {"jvm/Fix.java": TRIAD_PROD,
                 "tests/test_fix.py": TRIAD_NO_REGRESSION},
                "fix: repair emitter crash",
            )
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn(sha, proc.stdout)
            self.assertIn("regression", proc.stdout)

    def test_missing_positive_fails(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            sha = _commit(
                repo, env,
                {"jvm/Fix.java": TRIAD_PROD,
                 "tests/test_fix.py": TRIAD_NO_POSITIVE},
                "fix: repair emitter crash",
            )
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn(sha, proc.stdout)
            self.assertIn("positive", proc.stdout)

    def test_missing_negative_fails(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            sha = _commit(
                repo, env,
                {"jvm/Fix.java": TRIAD_PROD,
                 "tests/test_fix.py": TRIAD_NO_NEGATIVE},
                "fix: repair emitter crash",
            )
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn(sha, proc.stdout)
            self.assertIn("negative", proc.stdout)

    def test_fix_touching_zero_tests_fails(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            sha = _commit(
                repo, env, {"jvm/Fix.java": TRIAD_PROD},
                "fix: repair emitter crash",
            )
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn(sha, proc.stdout)
            for leg in ("regression", "positive", "negative"):
                self.assertIn(leg, proc.stdout)

    def test_pure_docs_commit_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            _commit(repo, env, {"docs/guide.md": "words\n"},
                    "docs(api): update guide")
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_pure_feat_commit_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            _commit(repo, env, {"jvm/Parser.java": "public class P {}\n"},
                    "feat(parser): new syntax")
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_range_checks_every_fix_commit(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            base = _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            good = _commit(
                repo, env,
                {"jvm/A.java": TRIAD_PROD, "tests/test_a.py": TRIAD_FULL},
                "fix: first defect",
            )
            bad = _commit(
                repo, env,
                {"jvm/B.java": TRIAD_PROD,
                 "tests/test_b.py": TRIAD_NO_NEGATIVE},
                "fix: second defect",
            )
            proc = _run_triad(
                repo, env, ["--check-fix-triad", "%s..HEAD" % base])
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn(bad, proc.stdout)
            self.assertIn("negative", proc.stdout)
            proc = _run_triad(
                repo, env, ["--check-fix-triad", "%s..%s" % (base, good)])
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_json_output_format(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            sha = _commit(
                repo, env,
                {"jvm/Fix.java": TRIAD_PROD,
                 "tests/test_fix.py": TRIAD_NO_REGRESSION},
                "fix: repair emitter crash",
            )
            payload = repo / "triad.json"
            proc = _run_triad(
                repo, env,
                ["--check-fix-triad", "HEAD", "--json", str(payload)],
            )
            self.assertEqual(proc.returncode, 1, proc.stdout)
            data = json.loads(payload.read_text(encoding="utf-8"))
            self.assertEqual(data["mode"], "fix-triad")
            self.assertFalse(data["ok"])
            self.assertEqual(len(data["commits"]), 1)
            entry = data["commits"][0]
            self.assertEqual(entry["sha"], sha)
            self.assertEqual(entry["commit"], sha)
            self.assertEqual(entry["missing"], ["regression"])
            self.assertFalse(entry["passed"])
            self.assertEqual(data["failures"][0]["sha"], sha)

    def test_staged_changes_checked(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            (repo / "jvm" / "Fix.java").parent.mkdir(parents=True,
                                                     exist_ok=True)
            (repo / "jvm" / "Fix.java").write_text(
                TRIAD_PROD, encoding="utf-8")
            (repo / "tests" / "test_fix.py").parent.mkdir(parents=True,
                                                          exist_ok=True)
            (repo / "tests" / "test_fix.py").write_text(
                TRIAD_FULL, encoding="utf-8")
            subprocess.run(["git", "-C", str(repo), "add", "-A"], check=True,
                           env=env, timeout=60)
            proc = _run_triad(repo, env, ["--check-fix-triad", "--staged"])
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            subprocess.run(
                ["git", "-C", str(repo), "commit", "-qm", "feat: baseline"],
                check=True, env=env, timeout=60,
            )
            with (repo / "jvm" / "Fix.java").open("a",
                                                  encoding="utf-8") as handle:
                handle.write("// tweak\n")
            subprocess.run(["git", "-C", str(repo), "add", "-A"], check=True,
                           env=env, timeout=60)
            proc = _run_triad(repo, env, ["--check-fix-triad", "--staged"])
            self.assertEqual(proc.returncode, 1, proc.stdout)
            for leg in ("regression", "positive", "negative"):
                self.assertIn(leg, proc.stdout)

    def test_require_triad_flags_docs_commit(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo, env = self._repo(tmp)
            _commit(repo, env, {"README.md": "hi\n"}, "feat: initial")
            _commit(repo, env, {"docs/guide.md": "words\n"},
                    "docs(api): update guide")
            proc = _run_triad(repo, env, ["--check-fix-triad", "HEAD"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            proc = _run_triad(
                repo, env,
                ["--check-fix-triad", "HEAD", "--require-triad"])
            self.assertEqual(proc.returncode, 1, proc.stdout)


class SyntheticKernelEmitterTest(unittest.TestCase):
    """INV-TEST-004: hand-built emitter modules banned under native-hs/.

    positive (+): valid canonical corpus-adjacent modules pass clean.
    negative (-): newly added *LiveWasiEmitter* / *LiveKernels* /
    *ExpandedCorpus* / *LiveBenchCorpus* modules are refused
    fail-closed (``--check`` exits non-zero; corrupt hand-built
    benchmark emitters never back head-to-head ratios).
    """

    def test_banned_fingerprints_flagged(self):
        for rel in (
            "native-hs/WasmGcLiveWasiEmitter.hs",
            "native-hs/LlvmPhaseBExpandedCorpus.hs",
            "native-hs/synth/ClrLiveKernelsTier3.hs",
            "native-hs/FooLiveBenchCorpus.hs",
        ):
            matched = lint.is_synthetic_kernel_emitter(rel)
            self.assertIsNotNone(matched, msg=rel)
            findings = lint.scan_synthetic_kernel_emitters(Path(rel), rel)
            self.assertEqual(len(findings), 1)
            self.assertEqual(findings[0]["rule"],
                             "synthetic-kernel-emitter")
            self.assertIn("INV-TEST-004", findings[0]["message"])

    def test_clean_modules_pass(self):
        for rel in (
            "native-hs/Collatz.hs",
            "native-hs/LiveKernelNotes.md",
            "jvm/WasmGcLiveWasiEmitter.hs",
            "other/LiveKernels.hs",
            "native-hs/subdir/Helper.java",
        ):
            self.assertIsNone(lint.is_synthetic_kernel_emitter(rel),
                              msg=rel)
            self.assertEqual(
                lint.scan_synthetic_kernel_emitters(Path(rel), rel), [])

    def test_check_fails_on_new_emitter_module(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            mod = root / "native-hs"
            mod.mkdir(parents=True)
            (mod / "SneakyLiveKernels.hs").write_text(
                "module Sneaky where\nx = 1\n", encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(SCRIPTS / "lint_ghc_quality.py"),
                 str(root), "--check"],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 1, proc.stdout)
            self.assertIn("synthetic-kernel-emitter", proc.stdout)


if __name__ == "__main__":
    unittest.main()
