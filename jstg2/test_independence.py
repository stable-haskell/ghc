# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 AC4: no module under jstg2/ imports anything from frontend or jvm."""

import ast
import pathlib
import sys
import unittest

ROOT = pathlib.Path(__file__).resolve().parent.parent
PACKAGE = ROOT / "jstg2"
FORBIDDEN = ("frontend", "jvm")
DYNAMIC = ("__import__", "import_module")


def _forbidden(module):
    return isinstance(module, str) and module.split(".")[0] in FORBIDDEN


def forbidden_imports(source, filename="<string>"):
    """Return (line, module) for every import of a forbidden top-level package."""
    found = []
    for node in ast.walk(ast.parse(source, filename)):
        if isinstance(node, ast.Import):
            found += [(node.lineno, alias.name) for alias in node.names if _forbidden(alias.name)]
        elif isinstance(node, ast.ImportFrom):
            if node.level == 0 and _forbidden(node.module):
                found.append((node.lineno, node.module))
        elif isinstance(node, ast.Call):
            func = node.func
            name = func.attr if isinstance(func, ast.Attribute) else getattr(func, "id", None)
            if name in DYNAMIC and node.args and isinstance(node.args[0], ast.Constant) and _forbidden(node.args[0].value):
                found.append((node.lineno, node.args[0].value))
    return found


class Independence(unittest.TestCase):
    def test_no_module_imports_frontend_or_jvm(self):
        modules = sorted(PACKAGE.rglob("*.py"))
        names = {path.name for path in modules}
        self.assertTrue({"canonical.py", "validate.py", "__main__.py", "test_independence.py"} <= names, names)
        for path in modules:
            with self.subTest(module=str(path.relative_to(ROOT))):
                self.assertEqual(forbidden_imports(path.read_text("utf-8"), str(path)), [])

    def test_scan_detects_planted_imports(self):
        planted = "\n".join(
            [
                "import json",
                "import frontend.serializer",
                "from jvm.compiler import reader",
                "import os, jvm",
                "import importlib",
                "importlib.import_module('frontend.x')",
                "__import__('jvm')",
            ]
        )
        found = [module for _, module in forbidden_imports(planted)]
        self.assertEqual(found.count("frontend.serializer"), 1)
        self.assertEqual(found.count("jvm.compiler"), 1)
        self.assertEqual(found.count("jvm"), 2)
        self.assertEqual(found.count("frontend.x"), 1)

    def test_scan_passes_clean_source(self):
        clean = "import json\nfrom . import canonical\nfrom jvmlike import x\nimport frontends\ntext = 'import frontend'\n"
        self.assertEqual(forbidden_imports(clean), [])

    def test_every_module_carries_the_license_identifier(self):
        for path in sorted(PACKAGE.rglob("*.py")):
            lines = path.read_text("utf-8").splitlines()
            head = lines[1:2] if lines and lines[0].startswith("#!") else lines[:1]
            with self.subTest(module=path.name):
                self.assertEqual(head, ["# SPDX-License-Identifier: Apache-2.0"])


if __name__ == "__main__":
    unittest.main()
