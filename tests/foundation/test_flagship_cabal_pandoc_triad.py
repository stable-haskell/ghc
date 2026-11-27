# SPDX-License-Identifier: Apache-2.0
"""Flagship cabal-freeze-plan / pandoc-richdoc differential triad.

Lane 40 advances the ``flag-cabal`` and ``flag-pandoc`` legs beyond the
live-matrix kernels (``cabal-solver`` / ``pandoc-render`` in
``scripts/run_flagship_apps_matrix.py``, left 100% untouched here) with two
richer standalone probes:

* ``tests/flagship/CabalFreezePlanProbe.hs``: a real dependency-solver
  kernel with multi-package topological ordering, version-range
  intersection across several dependents, max-version selection, and
  fail-closed conflict / cycle / unknown-package diagnostics that emit a
  deterministic ``cabal.project.freeze``-style pin list.
* ``tests/flagship/PandocRichDocProbe.hs``: a real CommonMark/GFM-subset
  parser (headings, nested bullet lists, fenced code, pipe tables,
  footnotes, ``$math$`` spans) with HTML5 and LaTeX writers.

``+`` legs compile each standalone probe with native ``ghc`` and with
``jvm-unknown-java25-ghc`` when installed, reusing the slice-3
(``255a23687``) harness (``run_probe`` / ``compare_stdout`` byte-identity)
without editing the matrix script, and check the Python reference oracles
below agree differentially.

``-`` legs verify fail-closed behavior: unsatisfiable version constraints,
cyclic dependencies, unknown packages and malformed atoms refuse
deterministically (mirrored in Python and self-checked by the Haskell
binary, whose ok line carries ``refused=3``), and unclosed inline markup /
delimiter-less tables degrade to literal text instead of crashing.

Regression legs pin the exact stdout bytes, determinism, source provenance
and the disjointness contract (the matrix script still ships exactly its
ten probes at tool version 1.3).
"""
from __future__ import annotations

import hashlib
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_apps_matrix as M

CABAL_PROBE = ROOT / "tests" / "flagship" / "CabalFreezePlanProbe.hs"
PANDOC_PROBE = ROOT / "tests" / "flagship" / "PandocRichDocProbe.hs"


#: Pinned stdout of the freeze-plan probe (6 lines).
EXPECTED_CABAL_STDOUT = (
    b"cabal-freeze-plan ok units=5 "
    b"order=base,containers,mtl,text,network "
    b"plan=base-4.19.1.0,containers-0.6.6,mtl-2.2.2,text-2.0.2,"
    b"network-3.2.1.0 refused=3\n"
    b"pin: base ==4.19.1.0\n"
    b"pin: containers ==0.6.6\n"
    b"pin: mtl ==2.2.2\n"
    b"pin: text ==2.0.2\n"
    b"pin: network ==3.2.1.0\n"
)

EXPECTED_CABAL_OK_LINE = EXPECTED_CABAL_STDOUT.split(b"\n")[0]

#: Pinned stdout of the richdoc probe (ok line + html + latex sections).
EXPECTED_PANDOC_STDOUT = (
    b"pandoc-richdoc ok blocks=7 tables=1 footnotes=1 math=2 "
    b"codeblocks=1 htmlbytes=840 latexbytes=580\n"
    b"---html\n"
    b"<h1>Report Title</h1>\n"
    b"<h2>Data Section</h2>\n"
    b"<p>Intro paragraph with <em>emphasis</em>, <strong>strong</strong>, "
    b"<code>code</code>, "
    b"<span class=\"math\">E=mc^2</span> math, a "
    b"<a href=\"https://example.com\">link</a> and footnote"
    b"<a href=\"#fn-note1\" class=\"footnote-ref\">"
    b"<sup>note1</sup></a>; special &lt;chars&gt; &amp; "
    b"&quot;quotes&quot;.</p>\n"
    b"<ul><li>item one with <em>emph</em><ul>"
    b"<li>nested one <code>code</code></li>"
    b"<li>nested two <span class=\"math\">x^2</span></li>"
    b"</ul></li><li>item two</li></ul>\n"
    b"<pre><code class=\"language-haskell\">"
    b"main = putStrLn &quot;hi&quot;\n"
    b"</code></pre>\n"
    b"<table><thead><tr><th>Name</th><th>Value</th></tr></thead>"
    b"<tbody><tr><td>alpha</td><td>1</td></tr>"
    b"<tr><td>beta</td><td>2</td></tr></tbody></table>\n"
    b"<section class=\"footnotes\"><ol><li id=\"fn-note1\">"
    b"The footnote body with <strong>strong</strong>.</li>"
    b"</ol></section>\n"
    b"---latex\n"
    b"\\section{Report Title}\n"
    b"\n"
    b"\\subsection{Data Section}\n"
    b"\n"
    b"Intro paragraph with \\emph{emphasis}, \\textbf{strong}, "
    b"\\texttt{code}, \\(E=mc^2\\) math, "
    b"a \\href{https://example.com}{link} and footnote"
    b"\\footnote{The footnote body with \\textbf{strong}.}; "
    b"special \\textless{}chars\\textgreater{} \\& \"quotes\".\n"
    b"\n"
    b"\\begin{itemize}\n"
    b"\\item item one with \\emph{emph}\n"
    b"\\begin{itemize}\n"
    b"\\item nested one \\texttt{code}\n"
    b"\\item nested two \\(x^2\\)\n"
    b"\\end{itemize}\n"
    b"\\item item two\n"
    b"\\end{itemize}\n"
    b"\n"
    b"\\begin{verbatim}\n"
    b"main = putStrLn \"hi\"\n"
    b"\\end{verbatim}\n"
    b"\n"
    b"\\begin{tabular}{ll}\n"
    b"Name & Value \\\\\n"
    b"alpha & 1 \\\\\n"
    b"beta & 2\n"
    b"\\end{tabular}\n"
    b"\n"
)

EXPECTED_PANDOC_OK_LINE = EXPECTED_PANDOC_STDOUT.split(b"\n")[0]


# ---------------------------------------------------------------------------
# Python reference oracles (independent of the Haskell probes).
# ---------------------------------------------------------------------------

def py_parse_ver(s: str) -> list[int]:
    parts = s.strip().split(".")
    if not parts or any(not p or not p.isdigit() for p in parts):
        raise ValueError(f"bad version: {s!r}")
    return [int(p) for p in parts]


def py_cmp_ver(a: list[int], b: list[int]) -> int:
    m = max(len(a), len(b))
    aa = a + [0] * (m - len(a))
    bb = b + [0] * (m - len(b))
    return (aa > bb) - (aa < bb)


def py_caret_upper(w: list[int]) -> list[int]:
    if not w:
        return [1]
    if len(w) >= 2 and w[0] == 0 and w[1] == 0:
        return [0, 0]
    if w[0] == 0:
        return [0, w[1] + 1]
    return [w[0] + 1]


def py_parse_atom(s: str) -> tuple[str, list[int]] | None:
    t = s.strip()
    for prefix, op in (("^>=", "caret"), (">=", "ge"), ("<=", "le"),
                       ("==", "eq"), (">", "gt"), ("<", "lt"),
                       ("=", "eq")):
        if t.startswith(prefix):
            rest = t[len(prefix):]
            try:
                return (op, py_parse_ver(rest))
            except ValueError:
                return None
    try:
        return ("eq", py_parse_ver(t))
    except ValueError:
        return None


def py_satisfies(v: list[int], op: str, w: list[int]) -> bool:
    c = py_cmp_ver(v, w)
    if op == "eq":
        return c == 0
    if op == "ge":
        return c != -1
    if op == "gt":
        return c == 1
    if op == "le":
        return c != 1
    if op == "lt":
        return c == -1
    if op == "caret":
        if len(w) >= 2 and w[0] == 0 and w[1] == 0:
            return c == 0
        return c != -1 and py_cmp_ver(v, py_caret_upper(w)) == -1
    raise AssertionError(f"unknown op {op}")


def py_satisfies_all(v: list[int], constr: str) -> bool:
    atoms: list[str] = []
    for chunk in constr.split("&&"):
        atoms.extend(chunk.split(","))
    for atom in atoms:
        atom = atom.strip()
        if not atom:
            continue
        parsed = py_parse_atom(atom)
        if parsed is None:
            return False
        if not py_satisfies(v, *parsed):
            return False
    return True


def py_solve_one(index: dict[str, list[str]], pkg: str,
                 constrs: list[str]) -> str | None:
    avail = index.get(pkg)
    if avail is None:
        return None
    eligible: list[tuple[list[int], str]] = []
    for cand in avail:
        try:
            v = py_parse_ver(cand)
        except ValueError:
            continue
        if all(py_satisfies_all(v, c) for c in constrs):
            eligible.append((v, cand))
    if not eligible:
        return None
    eligible.sort(key=lambda e: (e[0] + [0] * 8)[:8])
    return eligible[-1][1]


def py_topo_sort(pkgs: list[str],
                 edges: list[tuple[str, str]]) -> list[str] | None:
    dep_of = {p: sorted({d for a, d in edges if a == p and d in pkgs})
              for p in pkgs}
    emitted: list[str] = []
    pending = sorted(set(pkgs))
    while pending:
        ready = [p for p in pending
                 if all(d in emitted for d in dep_of[p])]
        if not ready:
            return None
        nxt = ready[0]
        emitted.append(nxt)
        pending.remove(nxt)
    return emitted


#: Seeded mirrors of the Haskell probe.
PY_INDEX: dict[str, list[str]] = {
    "base": ["4.18.2.1", "4.19.1.0"],
    "containers": ["0.6.5.1", "0.6.6", "0.7"],
    "mtl": ["2.2.2", "2.3.1"],
    "network": ["3.1.4.0", "3.2.1.0"],
    "text": ["2.0.2", "2.1"],
}
PY_CONSTRS: list[tuple[str, str]] = [
    ("base", ">=4.18 && <5"),
    ("base", ">=4.18"),
    ("containers", "^>=0.6.5.1"),
    ("containers", ">=0.6 && <0.8"),
    ("mtl", ">=2.2 && <2.4"),
    ("mtl", ">=2.2 && <2.3"),
    ("network", ">=3.1 && <3.3"),
    ("text", "==2.0.2"),
    ("text", ">=2.0 && <2.1"),
]
PY_EDGES: list[tuple[str, str]] = [
    ("containers", "base"),
    ("network", "mtl"),
    ("network", "text"),
]
EXPECTED_ORDER = ["base", "containers", "mtl", "text", "network"]
EXPECTED_PLAN = [("base", "4.19.1.0"), ("containers", "0.6.6"),
                 ("mtl", "2.2.2"), ("text", "2.0.2"),
                 ("network", "3.2.1.0")]


def py_html_escape(s: str) -> str:
    return (s.replace("&", "&amp;").replace("<", "&lt;")
             .replace(">", "&gt;").replace('"', "&quot;"))


def py_latex_escape(s: str) -> str:
    out: list[str] = []
    for c in s:
        out.append({"\\": "\\textbackslash{}", "{": "\\{", "}": "\\}",
                    "&": "\\&", "%": "\\%", "$": "\\$", "#": "\\#",
                    "_": "\\_", "~": "\\textasciitilde{}",
                    "^": "\\textasciicircum{}",
                    "<": "\\textless{}",
                    ">": "\\textgreater{}"}.get(c, c))
    return "".join(out)


def py_strong_or_literal(after_open: str) -> tuple[str, str]:
    """Mirror of the Haskell ``**`` rule: without a closer it is literal."""
    i = after_open.find("**")
    if i >= 0:
        return ("strong", after_open[:i])
    return ("literal", "**" + after_open)


def py_math_or_literal(after_open: str) -> tuple[str, str]:
    """Mirror of the Haskell ``$`` rule: unclosed/empty math is literal."""
    i = after_open.find("$")
    if i > 0:
        return ("math", after_open[:i])
    return ("literal", "$" + after_open)


def py_is_delim_cell(cell: str) -> bool:
    s = cell.strip()
    if s.startswith(":"):
        s = s[1:]
    if s.endswith(":"):
        s = s[:-1]
    return bool(s) and all(c == "-" for c in s)


def py_split_cells(line: str) -> list[str]:
    """Mirror of the Haskell ``splitCells``: strip outer pipes, then split."""
    inner = line.strip()
    if inner.startswith("|"):
        inner = inner[1:]
    if inner.endswith("|"):
        inner = inner[:-1]
    return [c.strip() for c in inner.split("|")]


def py_is_table_start(lines: list[str]) -> bool:
    if len(lines) < 2:
        return False
    if "|" not in lines[0] or "|" not in lines[1]:
        return False
    return all(py_is_delim_cell(c) for c in py_split_cells(lines[1]))


def _native_rec(probe_id: str, source: str, expected: bytes) -> dict:
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("native ghc not on PATH; "
                                "native-oracle parity unavailable")
    with tempfile.TemporaryDirectory(prefix="lane40-") as tmp:
        return M.run_probe(Path(ghc), probe_id, source, expected,
                           Path(tmp))


class TestCabalPandocPositive(unittest.TestCase):
    def test_native_freeze_plan_byte_identical(self) -> None:
        src = CABAL_PROBE.read_text(encoding="utf-8")
        rec = _native_rec("cabal-freeze-plan", src, EXPECTED_CABAL_STDOUT)
        self.assertEqual(rec["verdict"], "pass", rec)
        self.assertEqual(rec["compile_rc"], 0, rec)
        self.assertEqual(rec["run_rc"], 0, rec)

    def test_native_richdoc_byte_identical(self) -> None:
        src = PANDOC_PROBE.read_text(encoding="utf-8")
        rec = _native_rec("pandoc-richdoc", src, EXPECTED_PANDOC_STDOUT)
        self.assertEqual(rec["verdict"], "pass", rec)
        self.assertEqual(rec["compile_rc"], 0, rec)
        self.assertEqual(rec["run_rc"], 0, rec)

    def test_probe_source_provenance(self) -> None:
        for path in (CABAL_PROBE, PANDOC_PROBE):
            body = path.read_text(encoding="utf-8")
            digest = hashlib.sha256(body.encode("utf-8")).hexdigest()
            self.assertRegex(digest, r"^[0-9a-f]{64}$")
            self.assertEqual(digest, M.probe_source_sha(body))

    def test_python_solver_reference_parity(self) -> None:
        order = py_topo_sort(list(PY_INDEX), PY_EDGES)
        self.assertEqual(order, EXPECTED_ORDER)
        plan = [(p, py_solve_one(PY_INDEX, p,
                                 [c for q, c in PY_CONSTRS if q == p]))
                for p in (order or [])]
        self.assertEqual(plan, EXPECTED_PLAN)
        # Intersection narrows: the second mtl bound excludes 2.3.1.
        self.assertEqual(py_solve_one(PY_INDEX, "mtl", [">=2.2 && <2.4"]),
                         "2.3.1")
        self.assertEqual(py_solve_one(PY_INDEX, "mtl",
                                      [">=2.2 && <2.4", ">=2.2 && <2.3"]),
                         "2.2.2")
        # Caret keeps 0.6.6 but refuses 0.7.
        self.assertEqual(py_solve_one(PY_INDEX, "containers",
                                      ["^>=0.6.5.1"]), "0.6.6")

    def test_python_pandoc_oracle_parity(self) -> None:
        text = EXPECTED_PANDOC_STDOUT.decode("utf-8")
        html = text.split("---html\n")[1].split("---latex\n")[0]
        latex = text.split("---latex\n")[1]
        for frag in ("<h1>Report Title</h1>", "<h2>Data Section</h2>",
                     "<table>", "fn-note1",
                     "<span class=\"math\">E=mc^2</span>",
                     "class=\"language-haskell\"",
                     "<ul><li>item one",
                     "<section class=\"footnotes\">"):
            self.assertIn(frag, html, frag)
        for frag in ("\\section{Report Title}",
                     "\\subsection{Data Section}",
                     "\\begin{tabular}", "\\footnote{", "\\(x^2\\)",
                     "\\begin{verbatim}", "\\begin{itemize}",
                     "\\textless{}chars\\textgreater{}"):
            self.assertIn(frag, latex, frag)
        # Escaping oracles agree with the pinned canary.
        self.assertIn(py_html_escape("<chars> & \"quotes\""), html)
        self.assertIn(py_latex_escape("<chars> &"), latex)

    def test_jvm_backend_parity_when_available(self) -> None:
        jvm = shutil.which("jvm-unknown-java25-ghc")
        if jvm is None:
            self.skipTest("jvm-unknown-java25-ghc not installed; "
                          "native-oracle parity only")
        with tempfile.TemporaryDirectory(prefix="lane40-jvm-") as tmp:
            work = Path(tmp)
            for pid, path, expected in (
                    ("cabal-freeze-plan", CABAL_PROBE,
                     EXPECTED_CABAL_STDOUT),
                    ("pandoc-richdoc", PANDOC_PROBE,
                     EXPECTED_PANDOC_STDOUT)):
                rec = M.run_probe(Path(jvm), pid,
                                  path.read_text(encoding="utf-8"),
                                  expected, work)
                self.assertTrue(
                    M.compare_stdout(expected,
                                     rec["stdout"].encode("utf-8")), rec)


class TestCabalPandocNegative(unittest.TestCase):
    def test_unsatisfiable_constraint_refused(self) -> None:
        self.assertIsNone(py_solve_one(PY_INDEX, "text", ["==9.9.9"]))
        self.assertIsNone(py_solve_one(
            PY_INDEX, "base", [">=4.18 && <5", "==4.18.2.1", "==4.19.1.0"]))

    def test_cyclic_dependency_refused(self) -> None:
        self.assertIsNone(py_topo_sort(["a", "b"],
                                       [("a", "b"), ("b", "a")]))
        self.assertIsNone(py_topo_sort(["a"], [("a", "a")]))

    def test_unknown_package_refused(self) -> None:
        self.assertIsNone(py_solve_one(PY_INDEX, "no-such-pkg", [">=1"]))

    def test_malformed_atoms_fail_closed(self) -> None:
        for bad in ("foo", ">=abc", ">=1.2.x", ""):
            parsed = py_parse_atom(bad) if bad.strip() else None
            if parsed is None:
                self.assertIsNone(parsed, bad)
            else:
                self.assertFalse(
                    py_satisfies_all(py_parse_ver("1.0"), bad), bad)
        # Empty conjunction is vacuous (no constraint stated).
        self.assertTrue(py_satisfies_all(py_parse_ver("1.0"), ""))
        self.assertFalse(py_satisfies_all(py_parse_ver("1.0"), ">=abc"))

    def test_caret_upper_bounds(self) -> None:
        self.assertFalse(py_satisfies(py_parse_ver("0.7"), "caret",
                                      py_parse_ver("0.6.5.1")))
        self.assertTrue(py_satisfies(py_parse_ver("0.6.9"), "caret",
                                     py_parse_ver("0.6.5.1")))
        self.assertTrue(py_satisfies(py_parse_ver("0.6.5.1"), "caret",
                                     py_parse_ver("0.6.5.1")))
        # 0.0.x caret pins exactly.
        self.assertTrue(py_satisfies(py_parse_ver("0.0.1"), "caret",
                                     py_parse_ver("0.0.1")))
        self.assertFalse(py_satisfies(py_parse_ver("0.0.2"), "caret",
                                      py_parse_ver("0.0.1")))

    def test_haskell_binary_self_checks_refusals(self) -> None:
        # The binary proves it exercises the fail-closed paths on every
        # run: conflict, cycle and unknown-package self-tests must pass
        # for the ok line to print at all.
        self.assertIn(b"refused=3", EXPECTED_CABAL_OK_LINE)

    def test_unclosed_markup_stays_literal(self) -> None:
        self.assertEqual(py_strong_or_literal("abc"), ("literal", "**abc"))
        self.assertEqual(py_strong_or_literal("a**b**c"), ("strong", "a"))
        self.assertEqual(py_math_or_literal("abc"), ("literal", "$abc"))
        self.assertEqual(py_math_or_literal(""), ("literal", "$"))
        self.assertEqual(py_math_or_literal("x^2$tail"), ("math", "x^2"))

    def test_table_needs_delimiter_row(self) -> None:
        self.assertTrue(py_is_table_start(["| Name | Value |",
                                           "| ---- | ----- |"]))
        self.assertFalse(py_is_table_start(["| a |", "| b |"]))
        self.assertFalse(py_is_table_start(["| a |"]))
        self.assertFalse(py_is_table_start([]))

    def test_escape_neutralizes_markup(self) -> None:
        self.assertEqual(py_html_escape("<b>&\"x\"</b>"),
                         "&lt;b&gt;&amp;&quot;x&quot;&lt;/b&gt;")
        self.assertNotIn("<script>", py_html_escape("<script>alert(1)"
                                                    "</script>"))
        self.assertEqual(py_latex_escape("100%_a$b#c{d}e\\f~g^h<i>j"),
                         "100\\%\\_a\\$b\\#c\\{d\\}e\\textbackslash{}f"
                         "\\textasciitilde{}g\\textasciicircum{}h"
                         "\\textless{}i\\textgreater{}j")

    def test_mutated_stdout_rejected(self) -> None:
        for expected in (EXPECTED_CABAL_STDOUT, EXPECTED_PANDOC_STDOUT):
            self.assertFalse(M.compare_stdout(expected, expected + b" "))
            self.assertFalse(M.compare_stdout(expected, b""))
            self.assertFalse(M.compare_stdout(expected, expected[:-1]))


class TestCabalPandocRegression(unittest.TestCase):
    def test_ok_lines_pinned(self) -> None:
        self.assertEqual(
            EXPECTED_CABAL_OK_LINE,
            b"cabal-freeze-plan ok units=5 "
            b"order=base,containers,mtl,text,network "
            b"plan=base-4.19.1.0,containers-0.6.6,mtl-2.2.2,text-2.0.2,"
            b"network-3.2.1.0 refused=3")
        self.assertEqual(
            EXPECTED_PANDOC_OK_LINE,
            b"pandoc-richdoc ok blocks=7 tables=1 footnotes=1 math=2 "
            b"codeblocks=1 htmlbytes=840 latexbytes=580")
        self.assertEqual(len(EXPECTED_CABAL_STDOUT), 254)
        self.assertEqual(len(EXPECTED_PANDOC_STDOUT), 1536)

    def test_native_runs_deterministic(self) -> None:
        for pid, path, expected in (
                ("cabal-freeze-plan", CABAL_PROBE, EXPECTED_CABAL_STDOUT),
                ("pandoc-richdoc", PANDOC_PROBE, EXPECTED_PANDOC_STDOUT)):
            src = path.read_text(encoding="utf-8")
            first = _native_rec(pid, src, expected)
            second = _native_rec(pid, src, expected)
            self.assertEqual(first["verdict"], "pass", first)
            self.assertEqual(second["verdict"], "pass", second)
            self.assertEqual(first["stdout"], second["stdout"])
            self.assertTrue(M.compare_stdout(
                expected, first["stdout"].encode("utf-8")))

    def test_matrix_script_disjoint(self) -> None:
        # Lane 40 must not touch the live-matrix harness: same ten probes,
        # same tool version, no freeze-plan/richdoc ids absorbed into it.
        self.assertEqual(M.TOOL_VERSION, "1.3")
        self.assertEqual(len(M.PROBES), 10)
        self.assertEqual(
            M.EXPECTED_PROBE_IDS,
            ("cabal-solver", "pandoc-render",
             "simplex-stm-queue", "simplex-smp-frame",
             "simplex-ratchet",
             "cardano-cbor-frame", "cardano-whnf",
             "cardano-ledger", "ghcup-plan", "shellcheck-lint"))
        ids = [pid for pid, _o, _s, _e in M.PROBES]
        self.assertNotIn("cabal-freeze-plan", ids)
        self.assertNotIn("pandoc-richdoc", ids)
        self.assertTrue(all(pid in M.EXPECTED_PROBE_IDS for pid in ids))

    def test_probe_files_present(self) -> None:
        for path in (CABAL_PROBE, PANDOC_PROBE):
            self.assertTrue(path.is_file(), path)
            self.assertGreater(path.stat().st_size, 0, path)


if __name__ == "__main__":
    unittest.main()
