# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w256 flag-sprawl sync (Python/Haskell
env-constant indirection + registry sync for the ``w254``/``ghcd``/
``ResidentSourceWorker`` flag family).

Defect: production environment reads through a named constant were
invisible to the audit.  A Python ``UPPER = "GHC_..."`` field read via
``clean.get(WORKER_ENV, "")`` (the resident-worker route knobs), a
``for key in TUPLE_CONST:`` loop read via ``clean.get(key, "")`` (the
adapter diag/ghcd tuples), and a Haskell ``ident = "GHC_..."`` binding
read via ``lookupEnv closureDirEnv`` (the testsuite-closure grants)
all inventoried as mention-only with ``0`` production readers, while
unregistered flags failed ``--check`` open (the registry simply did
not know them).

regression leg: synthetic trees replicating those exact production
shapes count their production reads (``0`` before the scanner fix);
the live repository shows the real ``w254``/``ghcd`` family with
production readers and honest buckets, and ``--check`` passes.
positive (+) leg: valid general inputs across the repaired paths
(defaults, multi-name tuples, alias chains, every override form,
loop-interval scoping, Haskell ``getEnv``/``setEnv``/qualified uses,
same-value duplicate definitions, same field name with different
values in different modules resolving file-locally).
negative (-) leg: unknown identifiers, non-``GHC_`` values,
uppercase segments, trailing-underscore fragments, conflicting
definitions in one file, multi-line definitions, non-string tuple
elements, out-of-interval loop variables, non-``os.environ``
subscript reads, and malformed literals all fail closed with no crash
and no phantom reads; an unregistered flag refuses ``--check``
fail-closed until the registry syncs it.

Fragment-built vocabulary (same convention as the sibling audit test
module): no exact ``GHC_...``/``ghcjvm....`` literal ever appears on
one source line here, so this module contributes zero live-registry
rows itself; every synthetic literal materializes at runtime inside a
temporary directory via f-string interpolation.
"""

import importlib.util
import json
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
    _sys.modules[name] = mod  # dataclasses need a registered module on py3.9
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")

# Fragment-built synthetic vocabulary: the ``GHC_`` heads below always
# end in ``_`` (audit-excluded), so no source line here names a toggle.
_W = "GHC_JVM_FIXTURE_" + "W256"
_ENV_A = _W + "A"
_ENV_B = _W + "B"
_TUP_X = _W + "X"
_TUP_Y = _W + "Y"
_TUP_Z = _W + "Z"
_S = "ghcjvm.fixture." + "w256"
_LEAF = _S + "leaf"

# Fragment-built live names under test (never spelled out, so asserting
# on them adds no test-side reference rows of its own).
_LIVE_RESIDENT = "GHC_JVM_" + "RESIDENT_WORKER"
_LIVE_RUNNER = "GHC_JVM_" + "RUNNER_HEAP"
_LIVE_CLASSPATH = "GHC_JVM_" + "WORKER_CLASSPATH"
_LIVE_STAGED = "GHC_JVM_" + "STAGED_PACKAGES"
_LIVE_DIAG = "GHC_TESTSUITE_" + "ADAPTER_DIAG_LOG"
_LIVE_VERBOSE = "GHC_TESTSUITE_" + "ADAPTER_VERBOSE"
_LIVE_EPOCH = "GHC_DAEMON_" + "EPOCH_SHA"
_LIVE_CLOSURE_DOCS = "GHC_JVM_EXTRA_CLOSURE_" + "DOCS_DIR"
_LIVE_CLOSURE_JAR = "GHC_JVM_EXTRA_CLOSURE_" + "JAR"
_LIVE_STACK = "ghcjvm.rts." + "stackLimit"
_LIVE_GHCD_SOCK = "GHC_JVM_" + "GHCD_SOCK"


def write_tree(root: Path, files: dict) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def scan_files(files: dict):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        write_tree(root, files)
        return audit.scan_root(root)


def occ_index(flags):
    """{(kind, name): {role: [(path, line)]}} for assertions."""
    out = {}
    for (kind, name), flag in flags.items():
        roles = {}
        for o in flag.occurrences:
            roles.setdefault(o.role, []).append((o.path, o.line))
        out[(kind, name)] = roles
    return out


def inventory_by_name(flags):
    return {(e.kind, e.name): e for e in audit.build_inventory(flags)}


class ConstantIndirectionRegressionTest(unittest.TestCase):
    """Regression: the exact w254 production shapes count reads."""

    WORKER_TREE = {
        "scripts/fixture_w256_worker.py": (
            "CLEAN_DEFAULT = \"\"\n"
            f'WORKER_ENV = "{_ENV_A}"\n'
            "def enabled(clean):\n"
            '    raw = clean.get(WORKER_ENV, "")\n'
            "    return raw.strip() in (\"1\", \"true\")\n"
        ),
        "native-hs/fixture/FixtureW256.hs": (
            "module FixtureW256 where\n"
            "import System.Environment (lookupEnv)\n"
            f'closureDirEnv = "{_ENV_B}"\n'
            "readClosure = lookupEnv closureDirEnv\n"
        ),
    }

    LOOP_TREE = {
        "scripts/fixture_w256_loop.py": (
            f'TUP_VARS = ("{_TUP_X}", "{_TUP_Y}")\n'
            "def enabled(clean):\n"
            "    for key in TUP_VARS:\n"
            '        raw = clean.get(key, "")\n'
            "        if raw.strip():\n"
            "            return True\n"
            "    return False\n"
        ),
    }

    def test_regression_python_const_read_counts(self):
        flags = scan_files(dict(self.WORKER_TREE))
        entries = inventory_by_name(flags)
        entry = entries[("env", _ENV_A)]
        # The defect: this production read was invisible (0 readers).
        self.assertEqual(entry.prod_reads, 1)
        self.assertEqual(entry.default, "unset")
        self.assertEqual(entry.bucket, "keep-diagnostic")

    def test_regression_haskell_binding_read_counts(self):
        flags = scan_files(dict(self.WORKER_TREE))
        entries = inventory_by_name(flags)
        entry = entries[("env", _ENV_B)]
        self.assertEqual(entry.prod_reads, 1)
        self.assertEqual(entry.bucket, "keep-diagnostic")

    def test_regression_loop_alias_reads_each_member(self):
        flags = scan_files(dict(self.LOOP_TREE))
        entries = inventory_by_name(flags)
        for name in (_TUP_X, _TUP_Y):
            self.assertEqual(entries[("env", name)].prod_reads, 1)

    def test_regression_live_w254_family_has_readers_and_buckets(self):
        flags = audit.scan_root(REPO)
        entries = inventory_by_name(flags)
        for name, minimum in (
            (_LIVE_RESIDENT, 1),
            (_LIVE_RUNNER, 1),
            (_LIVE_CLASSPATH, 1),
            (_LIVE_DIAG, 1),
            (_LIVE_VERBOSE, 1),
            (_LIVE_EPOCH, 1),
            (_LIVE_CLOSURE_DOCS, 1),
            (_LIVE_CLOSURE_JAR, 1),
        ):
            entry = entries[("env", name)]
            self.assertGreaterEqual(entry.prod_reads, minimum, name)
            self.assertEqual(entry.bucket, "keep-diagnostic", name)
        staged = entries[("env", _LIVE_STAGED)]
        self.assertGreaterEqual(staged.override_refs, 1)
        self.assertEqual(staged.bucket, "keep-diagnostic")
        stack = entries[("sysprop", _LIVE_STACK)]
        self.assertGreaterEqual(stack.prod_reads, 1)
        # Curated load-bearing RTS limit switch, not a commit-default wave.
        self.assertEqual(stack.bucket, "keep-diagnostic")
        # Honest test-only rows stay visibly dead instead of being dropped.
        for kind, name in (("env", _LIVE_GHCD_SOCK),):
            self.assertEqual(entries[(kind, name)].bucket, "retire-dead", name)
        reg = json.loads(
            (REPO / "docs/reports/flag-sprawl-registry.json").read_text(encoding="utf-8")
        )
        live = {(f["kind"], f["name"]): f for f in reg["flags"]}
        for name in (
            _LIVE_RESIDENT,
            _LIVE_RUNNER,
            _LIVE_CLASSPATH,
            _LIVE_STAGED,
            _LIVE_DIAG,
            _LIVE_VERBOSE,
            _LIVE_EPOCH,
            _LIVE_CLOSURE_DOCS,
            _LIVE_CLOSURE_JAR,
        ):
            self.assertIn(("env", name), live, name)
        self.assertEqual(live[("sysprop", _LIVE_STACK)]["bucket"], "keep-diagnostic")


class ConstantIndirectionPositiveTest(unittest.TestCase):
    """Positive (+): valid general inputs across the repaired paths."""

    def test_positive_default_extraction_and_qualified_use(self):
        flags = scan_files(
            {
                "scripts/fixture_w256_default.py": (
                    f'WORKER_ENV = "{_ENV_A}"\n'
                    "import fixture_w256_worker as w\n"
                    '    raw = clean.get(WORKER_ENV, "dflt")\n'
                    "    other = w.WORKER_ENV\n"
                ),
                "native-hs/fixture/FixtureW256Q.hs": (
                    "module FixtureW256Q where\n"
                    "import System.Environment (getEnv, setEnv)\n"
                    f'otherEnv = "{_TUP_X}"\n'
                    "readIt = getEnv FixtureW256Q.otherEnv\n"
                    "writeIt v = setEnv FixtureW256Q.otherEnv v\n"
                ),
            }
        )
        entries = inventory_by_name(flags)
        self.assertEqual(entries[("env", _ENV_A)].default, "dflt")
        self.assertEqual(entries[("env", _ENV_A)].prod_reads, 1)
        qual = entries[("env", _TUP_X)]
        self.assertEqual(qual.prod_reads, 1)
        self.assertEqual(qual.override_refs, 1)

    def test_positive_override_forms_and_alias_chain(self):
        flags = scan_files(
            {
                "scripts/fixture_w256_override.py": (
                    f'ORIG_ENV = "{_ENV_A}"\n'
                    f'ALIAS_ENV = ORIG_ENV\n'
                    "def scrub(env):\n"
                    "    env.pop(ALIAS_ENV, None)\n"
                    "    env.setdefault(ALIAS_ENV, \"x\")\n"
                    "    env[ALIAS_ENV] = \"y\"\n"
                ),
            }
        )
        entries = inventory_by_name(flags)
        entry = entries[("env", _ENV_A)]
        self.assertEqual(entry.override_refs, 3)
        self.assertEqual(entry.prod_reads, 0)

    def test_positive_loop_scoping_and_single_line_loop(self):
        flags = scan_files(
            {
                "scripts/fixture_w256_scope.py": (
                    f'TUP_VARS = ("{_TUP_X}", "{_TUP_Y}")\n'
                    f'OTHER_VARS = ("{_TUP_Z}",)\n'
                    "seen = []\n"
                    "def enabled(clean):\n"
                    "    for key in TUP_VARS:\n"
                    '        seen.append(clean.get(key, ""))\n'
                    "    for key in OTHER_VARS: seen.append(clean.get(key, \"\"))\n"
                    '    return clean.get(key, "")\n'
                ),
            }
        )
        entries = inventory_by_name(flags)
        # Each member reads exactly once; the trailing use sits past both
        # loop intervals and resolves to nothing.
        self.assertEqual(entries[("env", _TUP_X)].prod_reads, 1)
        self.assertEqual(entries[("env", _TUP_Y)].prod_reads, 1)
        self.assertEqual(entries[("env", _TUP_Z)].prod_reads, 1)

    def test_positive_same_value_duplicates_merge(self):
        flags = scan_files(
            {
                "scripts/fixture_w256_dup_a.py": f'DUP_ENV = "{_ENV_A}"\n',
                "scripts/fixture_w256_dup_b.py": (
                    f'DUP_ENV = "{_ENV_A}"\n'
                    '    raw = clean.get(DUP_ENV, "")\n'
                ),
                "native-hs/fixture/FixtureW256Dup.hs": (
                    "module FixtureW256Dup where\n"
                    "import System.Environment (lookupEnv)\n"
                    f'dupEnv = "{_ENV_B}"\n'
                    "readDup = lookupEnv dupEnv\n"
                ),
            }
        )
        entries = inventory_by_name(flags)
        self.assertEqual(entries[("env", _ENV_A)].prod_reads, 1)
        self.assertEqual(entries[("env", _ENV_B)].prod_reads, 1)

    def test_positive_cross_file_same_name_resolves_locally(self):
        # One Python module cannot rebind another's field, so the same
        # field name with different values in different files resolves
        # file-locally: the defining file mentions its literal, and only
        # the reading file's own value counts a read.  The live repo
        # relies on this (harnesses reuse generic helper names such as
        # per-module ``ENABLED``/``PROFILE_ENV`` across modules).
        flags = scan_files(
            {
                "scripts/fixture_w256_local_a.py": f'LOCAL_ENV = "{_ENV_A}"\n',
                "scripts/fixture_w256_local_b.py": (
                    f'LOCAL_ENV = "{_ENV_B}"\n'
                    '    raw = clean.get(LOCAL_ENV, "")\n'
                ),
            }
        )
        entries = inventory_by_name(flags)
        self.assertEqual(entries[("env", _ENV_A)].prod_reads, 0)
        self.assertGreaterEqual(entries[("env", _ENV_A)].prod_mentions, 1)
        self.assertEqual(entries[("env", _ENV_B)].prod_reads, 1)


class ConstantIndirectionNegativeTest(unittest.TestCase):
    """Negative (-): malformed and out-of-contract inputs fail closed."""

    def test_negative_unknown_identifiers_stay_invisible(self):
        flags = scan_files(
            {
                "scripts/fixture_w256_unknown.py": (
                    "def enabled(clean):\n"
                    '    return clean.get(NO_SUCH_IDENT, "")\n'
                ),
                "native-hs/fixture/FixtureW256Unknown.hs": (
                    "module FixtureW256Unknown where\n"
                    "import System.Environment (lookupEnv, getEnv, setEnv)\n"
                    "readIt = lookupEnv noSuchBinding\n"
                    "readIt2 = getEnv anotherMissing\n"
                    "writeIt v = setEnv thirdMissing v\n"
                ),
            }
        )
        names = [name for (kind, name) in flags if kind == "env"
                 and "W256" in name or "noSuch" in name.lower()]
        self.assertEqual(names, [])

    def test_negative_non_toggle_values_excluded(self):
        # The uppercase-segment literal below is audit-excluded by the
        # property-name gate (Java class names are not toggles); it is
        # spelled out because the gate, not fragmentation, must refuse it.
        flags = scan_files(
            {
                "scripts/fixture_w256_nontoggle.py": (
                    'BOGUS_ENV = "not-a-flag"\n'
                    'PATHS_ENV = "GHC_PATHS_W256"\n'
                    'WIDGET_ENV = "ghcjvm.Fixture.W256"\n'
                    'FRAG_ENV = "GHC_JVM"\n'
                    "def enabled(clean):\n"
                    '    a = clean.get(BOGUS_ENV, "")\n'
                    "    b = clean.get(PATHS_ENV, b)\n"
                    "    c = clean.get(WIDGET_ENV, c)\n"
                    "    d = clean.get(FRAG_ENV, d)\n"
                ),
            }
        )
        self.assertEqual(
            [key for key in flags if key[0] == "env"], []
        )

    def test_negative_conflicts_and_multiline_defs_fail_closed(self):
        # One file rebinding a field to a different value is genuinely
        # ambiguous at the use site, so the name resolves to nothing.
        # (The same field name in *different* files is independent --
        # one module cannot rebind another's field -- and resolves
        # file-locally; see the positive file-local test.  The live repo
        # relies on this: harnesses reuse generic helper names across
        # modules.)
        flags = scan_files(
            {
                "scripts/fixture_w256_conflict.py": (
                    f'CLASH_ENV = "{_ENV_A}"\n'
                    f'CLASH_ENV = "{_ENV_B}"\n'
                    '    raw = clean.get(CLASH_ENV, "")\n'
                ),
                "scripts/fixture_w256_multiline.py": (
                    "WORKER_ENV = (\n"
                    f'    "{_ENV_A}",\n'
                    ")\n"
                    "def enabled(clean):\n"
                    '    return clean.get(WORKER_ENV, "")\n'
                ),
                "scripts/fixture_w256_mixed.py": (
                    f'MIXED_VARS = ("{_TUP_X}", OTHER_THING)\n'
                    "def enabled(clean):\n"
                    "    for key in MIXED_VARS:\n"
                    '        return clean.get(key, "")\n'
                ),
            }
        )
        entries = inventory_by_name(flags)
        # Literals still mention, but no phantom reads are invented.
        self.assertEqual(entries[("env", _ENV_A)].prod_reads, 0)
        self.assertEqual(entries[("env", _ENV_B)].prod_reads, 0)
        self.assertEqual(entries[("env", _TUP_X)].prod_reads, 0)

    def test_negative_haskell_concat_def_and_non_env_subscript(self):
        flags = scan_files(
            {
                "native-hs/fixture/FixtureW256Concat.hs": (
                    "module FixtureW256Concat where\n"
                    "import System.Environment (lookupEnv)\n"
                    f'closureDirEnv = prefix ++ "{_ENV_B}"\n'
                    "readClosure = lookupEnv closureDirEnv\n"
                ),
                "scripts/fixture_w256_nonsubscript.py": (
                    f'WORKER_ENV = "{_ENV_A}"\n'
                    "def check(by_name):\n"
                    "    return by_name[WORKER_ENV]\n"
                ),
            }
        )
        entries = inventory_by_name(flags)
        # The concatenated binding never enters the table: the use is
        # unresolved and the literal stays a mention.
        hs = entries[("env", _ENV_B)]
        self.assertEqual(hs.prod_reads, 0)
        self.assertGreaterEqual(hs.prod_mentions, 1)
        # Only os.environ-subscript reads resolve; an inventory lookup
        # degrades to a mention instead of a phantom read.
        py = entries[("env", _ENV_A)]
        self.assertEqual(py.prod_reads, 0)
        self.assertGreaterEqual(py.prod_mentions, 1)

    def test_negative_unregistered_flag_refuses_check_until_synced(self):
        # Fail-closed registry gate for the w256 family: a production read
        # through a constant that the registry does not know refuses
        # --check until --write syncs it.
        import json as _json

        new_flag = _W + "NEW"
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(
                root,
                {
                    "scripts/fixture_w256_adapter.py": (
                        f'WORKER_ENV = "{_ENV_A}"\n'
                        "def enabled(clean):\n"
                        '    return clean.get(WORKER_ENV, "")\n'
                    ),
                },
            )
            reg, rep = root / "registry.json", root / "report.md"
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            self.assertEqual(audit.cmd_check(root, reg), 0)
            with open(root / "scripts/fixture_w256_adapter.py", "a",
                       encoding="utf-8") as handle:
                handle.write(f'NEW_ENV = "{new_flag}"\n')
                handle.write('    other = clean.get(NEW_ENV, "")\n')
            self.assertEqual(audit.cmd_check(root, reg), 1)
            problems = audit.check_entries(
                audit.build_inventory(audit.scan_root(root)),
                _json.loads(reg.read_text(encoding="utf-8")),
            )
            self.assertTrue(
                any("unregistered flag" in p and new_flag in p for p in problems),
                problems,
            )
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            self.assertEqual(audit.cmd_check(root, reg), 0)
