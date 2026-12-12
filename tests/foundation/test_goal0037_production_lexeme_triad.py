# SPDX-License-Identifier: Apache-2.0
"""GHC.Boot.TH.Ppr imports its symbol predicates from ghc-internal."""
import json
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import build_testsuite_closure as closure
import build_testsuite_closure_jar as archive


class LexemeClosure(unittest.TestCase):
    module = "GHC.Internal.Lexeme"
    filename = module + ".jstg.json"

    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.ppr = self.root / "ghc-boot-th-9.14_GHC.Boot.TH.Ppr.jstg.json"
        externals = [{"id": {"unit": "ghc-internal", "module": self.module,
                             "name": name, "ns": "v", "entity": "binding"}}
                     for name in ("isVarSymChar", "okSymChar")]
        self.ppr.write_text(json.dumps({"externals": externals}), encoding="utf-8")

    def refs(self):
        return archive._th_ref_docs([], [self.ppr], self.root, self.root, None)

    def test_ppr_predicates_have_defining_module_in_source_batch(self):
        self.assertIn((self.filename, "ghc-internal", "libraries/ghc-internal/src",
                       self.module), closure.CLOSURE_SPECS)

    def test_ppr_reaches_internal_lexeme(self):
        lexeme = self.root / self.filename
        lexeme.write_text("{}", encoding="utf-8")
        self.assertEqual(self.refs(), ([lexeme], []))

    def test_reexport_alone_does_not_resolve_definitions(self):
        (self.root / "ghc-boot-th-9.14_GHC.Lexeme.jstg.json").write_text(
            "{}", encoding="utf-8")
        self.assertEqual(self.refs(), ([], [self.module]))
