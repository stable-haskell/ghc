# SPDX-License-Identifier: Apache-2.0
"""Rule fixtures (Goal 0022 AC4): every JSTG-V2.md rule has a positive and a
negative fixture; positives are accepted; each negative is refused for exactly
the rule it names; the v1 bundle is refused."""

import json
import pathlib
import re
import sys
import unittest

ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from jstg2 import canonical, make_fixtures  # noqa: E402
from jstg2.validate import Finding, validate  # noqa: E402

FIXTURES = ROOT / "jstg2" / "fixtures"
SPEC = ROOT / "docs" / "spec" / "JSTG-V2.md"
V1_BUNDLE = ROOT / "patches" / "ghc" / "corpus" / "observed" / "bundle.txt"
NOT_FIXTURES = {"INDEX.json", "PROVENANCE.json"}

RULE_ID = re.compile(r"^\*\*(V[0-9]+\.[0-9]+|V-opt) —", re.MULTILINE)


def spec_rules(text):
    """Rule ids written in bold at the start of a line: **V1.1 — ..."""
    return RULE_ID.findall(text)


def index_problems(index, rules):
    """Why an INDEX does not give every rule a positive and a negative fixture."""
    problems = []
    for rule in rules:
        entry = index.get(rule, {})
        for kind in ("positive", "negative"):
            if not entry.get(kind):
                problems.append(f"{rule} has no {kind} fixture")
    for rule in sorted(set(index) - set(rules)):
        problems.append(f"INDEX names {rule}, which the spec does not have")
    return problems


def load_index():
    return json.loads((FIXTURES / "INDEX.json").read_text("utf-8"))


class SpecGuard(unittest.TestCase):
    def setUp(self):
        self.rules = spec_rules(SPEC.read_text("utf-8"))

    def test_parser_finds_a_plausible_rule_set(self):
        self.assertGreaterEqual(len(self.rules), 25)
        self.assertLessEqual(len(self.rules), 60)
        self.assertEqual(len(self.rules), len(set(self.rules)), "a rule id is defined twice")
        numbered = [rule for rule in self.rules if rule != "V-opt"]
        self.assertIn("V-opt", self.rules, "the Revision 4 opt-facts rule is documented")
        self.assertEqual({int(rule[1:].split(".")[0]) for rule in numbered}, set(range(1, 10)))
        for rule in ("V1.1", "V3.4", "V6.4", "V9.4"):
            self.assertIn(rule, self.rules)

    def test_parser_control(self):
        text = "**V1.1 — first.** text\n**V12.3 — second**\nprose **V2.2 — inline** only\n  **V3.3 — indented**\n**V4.4** no dash\n**V-opt — facts.**\n"
        self.assertEqual(spec_rules(text), ["V1.1", "V12.3", "V-opt"])

    def test_every_spec_rule_has_a_positive_and_a_negative_fixture(self):
        self.assertEqual(index_problems(load_index(), self.rules), [])

    def test_guard_detects_a_missing_or_unknown_rule(self):
        """Control on an index built from the spec, so it tests the guard, not the fixtures."""
        complete = {rule: {"negative": [f"{rule}.neg.x.json"], "positive": ["pos.x.json"]} for rule in self.rules}
        self.assertEqual(index_problems(complete, self.rules), [])
        broken = dict(complete)
        del broken["V3.4"]
        broken["V3.99"] = complete["V3.3"]
        emptied = dict(complete, **{"V6.2": {"negative": ["V6.2.neg.x.json"], "positive": []}})
        self.assertEqual(
            index_problems(broken, self.rules),
            ["V3.4 has no positive fixture", "V3.4 has no negative fixture", "INDEX names V3.99, which the spec does not have"],
        )
        self.assertEqual(index_problems(emptied, self.rules), ["V6.2 has no positive fixture"])

    def test_index_and_fixture_files_agree(self):
        index = load_index()
        listed = {name for entry in index.values() for kind in entry.values() for name in kind}
        on_disk = {p.name for p in FIXTURES.iterdir() if p.is_file()} - NOT_FIXTURES
        self.assertEqual(listed, on_disk)
        for rule, entry in index.items():
            for name in entry["negative"]:
                self.assertTrue(name.startswith(rule + ".neg."), name)
            for name in entry["positive"]:
                self.assertTrue(name.startswith("pos.") or name.startswith(rule + ".pos.synthetic-"), name)

    def test_n8_two_binders_merged_is_a_fixture(self):
        self.assertIn("V3.4.neg.merged-local-binders.json", load_index()["V3.4"]["negative"])


class Positives(unittest.TestCase):
    def test_v3_2_admits_frontend_root_main(self):
        """Hello shape: main::Main.main is a binder of a unit-main document."""
        data = (FIXTURES / "V3.2.pos.synthetic-root-main.json").read_bytes()
        self.assertEqual(validate(data), [])
        doc = canonical.parse(data)
        found = False
        for item in doc["bindings"]:
            for bind in item.get("binds", []):
                ident = bind["binder"]["id"]
                if ident.get("module") == ":Main" and ident.get("name") == "main" and "ord" not in ident:
                    found = True
                    self.assertEqual(ident.get("unit"), "main")
                    self.assertNotEqual(doc["module"]["name"], ":Main")
        self.assertTrue(found)

    def test_each_positive_fixture_has_no_finding(self):
        names = sorted({name for entry in load_index().values() for name in entry["positive"]})
        self.assertGreaterEqual(len([n for n in names if n.startswith("pos.")]), 12)
        for name in names:
            with self.subTest(fixture=name):
                self.assertEqual(validate((FIXTURES / name).read_bytes()), [])


class Negatives(unittest.TestCase):
    def test_each_negative_fixture_is_refused_for_exactly_its_rule(self):
        for rule, entry in sorted(load_index().items()):
            for name in entry["negative"]:
                with self.subTest(fixture=name):
                    data = (FIXTURES / name).read_bytes()
                    findings = validate(data)
                    self.assertIn(rule, [f.rule for f in findings])
                    self.assertTrue(make_fixtures.refused_only_for(rule, findings), findings)
                    if rule not in ("V1.1", "V1.3"):
                        canonical.parse(data)  # stays canonical, so it fails only for its rule

    def test_only_a_removed_header_key_may_add_v1_2(self):
        def f(rule, path="#"):
            return Finding(rule, path, "m")

        only = make_fixtures.refused_only_for
        self.assertTrue(only("V3.4", [f("V3.4"), f("V3.4")]))
        self.assertTrue(only("V2.6", [f("V1.2", "#/profile"), f("V2.6", "#/profile")]))
        self.assertFalse(only("V3.4", [f("V3.4"), f("V4.1")]))
        self.assertFalse(only("V2.6", [f("V1.2", "#/opt_flags"), f("V2.6")]))
        self.assertFalse(only("V2.6", [f("V1.2", "#/profile")]))
        self.assertFalse(only("V2.6", []))

    def test_merged_binders_message_names_the_second_binding(self):
        findings = validate((FIXTURES / "V3.4.neg.merged-local-binders.json").read_bytes())
        self.assertTrue(any("bound again" in f.message and "k#0" in f.message for f in findings), findings)
        self.assertEqual(validate((FIXTURES / "pos.C4Rec-O0.json").read_bytes()), [])

    def test_fixtures_are_what_the_generator_builds(self):
        built = make_fixtures.build()
        for name, data in sorted(built.items()):
            with self.subTest(fixture=name):
                self.assertEqual((FIXTURES / name).read_bytes(), data)


class V1Bundle(unittest.TestCase):
    def test_v1_bundle_is_refused(self):
        data = V1_BUNDLE.read_bytes()
        self.assertTrue(data.startswith(b"GHC-JVM-ADAPTER-BUNDLE-v0\n"))
        self.assertEqual([f.rule for f in validate(data)], ["V1.3"])

    def test_control_a_v2_document_passes_v1_3(self):
        document = (FIXTURES / "pos.C5Unar-O1.json").read_bytes()
        self.assertEqual(validate(document), [])
        self.assertEqual([f.rule for f in validate(b"GHC-JVM-ADAPTER-BUNDLE-v0\n" + document)], ["V1.3"])

    def test_non_objects_are_refused_and_objects_reach_v1_1(self):
        document = (FIXTURES / "pos.C5Unar-O1.json").read_bytes()
        self.assertEqual([f.rule for f in validate(b"[" + document + b"]")], ["V1.3"])
        self.assertEqual([f.rule for f in validate(b"GHC-JVM-ADAPTER-BUNDLE-v1\n")], ["V1.3"])
        self.assertEqual([f.rule for f in validate(b"")], ["V1.3"])
        self.assertEqual([f.rule for f in validate(document + b"\n")], ["V1.1"])


if __name__ == "__main__":
    unittest.main()
