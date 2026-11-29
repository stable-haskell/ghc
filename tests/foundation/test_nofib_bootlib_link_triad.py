# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the NoFib 101->113 bootlib link fix.

Defect (``/tmp/perf-w43/nofib-temurin-norm.json``, Temurin norm facet at
``matrix:7b48a7069a``): 10 previously-passing NoFib benchmarks regressed
to ``blocked: compile-failed`` with ``packaging failed: wired-image
emitter exit=3: ghc-jvm: link refused: reachable binding ... is refused:
call of <bootlib symbol> from unit <base/bytestring/containers>, which
is not in the program``. The failing shapes are all the same class:

* home bindings calling ``-O1`` boot-library specializations/workers in
  another unit (``binary-trees`` -> ``Text.Printf.$fPrintfArgInt_$sformatInt``,
  ``fft2``/``hartel/fft``/``mandel`` -> ``Data.Complex.$fFloatingComplex_$s$c[+-]``,
  ``Data.Complex.$w$smagnitude``, ``fasta``/``k-nucleotide`` ->
  ``Data.ByteString[.Char8].$whPutStrLn`` / ``getContents2``,
  ``last-piece`` -> ``Data.Map.Internal.balanceL_``), and
* home cascades whose root names a refused home binding
  (``n-body``/``spectral-norm``/``dom-lt`` ``Main.main2`` via ``Main.main1``,
  ``symalg`` ``BasicNumber.$fReadBasicNumber_$creadsPrec`` via
  ``BasicNumber.$fReadBasicNumber6``).

Two cooperating causes, both in the link-program assembly (never the
verdict soundness, which stays untouched):

1. ``Main.loadReferenceDocs`` (``jvm/compiler/.../Main.java``) selected
   reference documents by direct references of the fresh documents only.
   A reference document's own bindings are admitted against the program,
   so every transitively named module must itself be present; dropping
   them refused live dependents with "not in the program". The fix closes
   the needed set transitively (Note [Reference documents close
   transitively]): genuinely unreferenced documents still never load and
   genuinely missing modules still refuse exactly as before.
2. The executable lanes link against a frozen program of boot-archive
   docs plus the pre-exported library closure (``testsuite-closure``);
   nothing ensured the closure exists, so a tree without it silently ran
   the degraded lane (W43: ``closure_docs`` 3 vs 174 at baseline).
   ``scripts/run_nofib.py`` now ensures the closure before starting the
   batch driver, mirroring ``run_stock_ghc_testsuite.py``.

Regression legs: the exact W43 shapes are pinned (callers, callee
units/modules); the transitive loader fix is pinned in source; the
campaign ensure is pinned in source; live, a ``Main -> BootA -> BootB``
chain (BootB named only transitively) loads fully and admits end to
end -- on the old loader ``BootB`` stayed out and ``BootA`` refused
with the byte-identical W43 diagnostic.

Positive (+) legs: the admitted chain carries exact verdict refs
(``Main -> BootA -> BootB``); direct-only references load exactly the
direct set in argv order (no over-loading: an unreferenced decoy never
loads, custom filenames still always load); a real-corpus ``-O1`` export
(``binary-trees``) still names its bootlib specialization, which
resolves once the defining closure document is present.

Negative (-) legs: a genuinely missing module (``Ghost``) still refuses
``call of ... which is not in the program`` with no refs edge (fail
closed, never a silent edge); a corrupt reference document still fails
the load loudly instead of being skipped; the ``link refused``
soundness wording is untouched.
"""

import json
import shutil
import subprocess
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MAIN_JAVA = (
    REPO / "jvm/compiler/src/ghcjvm/compiler/Main.java"
)
ADMISSION_JAVA = (
    REPO / "jvm/compiler/src/ghcjvm/compiler/Admission.java"
)
LINKER_JAVA = REPO / "jvm/rts/src/ghcjvm/rts/Linker.java"
RUN_NOFIB = REPO / "scripts/run_nofib.py"
CLOSURE_BUILDER = REPO / "scripts/build_testsuite_closure.py"

# The 10 W43 regressions as (benchmark, refused caller, callee unit,
# callee module, callee binding). Kept as data so the suite names the
# exact real-corpus shapes it guards; the live legs below reproduce the
# shape class (transitive/direct bootlib reference + home cascade).
W43_SHAPES = (
    ("binary-trees", "Main.$w$wloop", "base-4.22.0.0", "Text.Printf",
     "$fPrintfArgInt_$sformatInt"),
    ("symalg", "BasicNumber.$fReadBasicNumber_$creadsPrec", None, None,
     "BasicNumber.$fReadBasicNumber6"),
    ("fasta", "Data.ByteString.Char8.$whPutStrLn", "bytestring-0.12.2.0",
     "Data.ByteString.Char8", "$whPutStrLn"),
    ("k-nucleotide", "Data.ByteString.getContents2", "bytestring-0.12.2.0",
     "Data.ByteString", "getContents2"),
    ("n-body", "Main.main2", None, None, "Main.main1"),
    ("spectral-norm", "Main.main2", None, None, "Main.main1"),
    ("dom-lt", "Main.main2", None, None, "Main.main1"),
    ("fft2", "Fourier.go2#0", "base-4.22.0.0", "Data.Complex",
     "$fFloatingComplex_$s$c+"),
    ("hartel/fft", "Fourier.$s$c-", "base-4.22.0.0", "Data.Complex",
     "$fFloatingComplex_$s$c-"),
    ("last-piece", "Main (via Data.Map)", "containers-0.8",
     "Data.Map.Internal", "balanceL_"),
    ("mandel", "Main (via Data.Complex)", "base-4.22.0.0", "Data.Complex",
     "$w$smagnitude"),
)


def _compact(obj) -> str:
    return json.dumps(obj, separators=(",", ":"))


def _gid(unit, module, name):
    return {"entity": "binding", "module": module, "name": name,
            "ns": "v", "unit": unit}


def _lid(name):
    return {"entity": "binding", "name": name, "ns": "v", "ord": 0}


def _binder(unit, module, name):
    return {"exported": True, "id": _gid(unit, module, name),
            "reps": ["lifted"]}


def _closure_fn(body, argname="x"):
    return {"args": [{"id": _lid(argname), "reps": ["lifted"]}],
            "body": body,
            "ccs": "dont-care",
            "free": [],
            "kind": "closure",
            "type_reps": ["lifted"],
            "update": "reentrant"}


def _app(fun, args):
    return {"args": args, "e": "app", "fun": fun}


def _vararg(name):
    return {"var": _lid(name)}


def _doc(unit, module, ihash, imports, binds):
    return {
        "bindings": [{"binds": binds, "kind": "bind", "rec": False}],
        "constructors": [],
        "externals": [],
        "format": "jstg",
        "interface": {"hash": ihash,
                      "imports": [{"hash": h, "module": m}
                                  for m, h in imports]},
        "module": {"name": module, "unit": unit},
        "opt": "-O1",
        "opt_flags": ["Opt_CSE"],
        "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft",
                    "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14",
                    "word_bits": 64},
        "requires": [],
        "tycons": [],
        "version": "2.2-draft",
    }


_HASH = {
    "BootA": "a" * 32,
    "BootB": "b" * 32,
    "Main": "c" * 32,
    "Decoy": "d" * 32,
}

_BINDERS = {
    # BootB.b_fn(x) = x: leaf, no program refs.
    "BootB": [{"binder": _binder("bootlib", "BootB", "b_fn"),
               "rhs": _closure_fn(_app(_lid("x"), []))}],
    # BootA.a_fn(p) = BootB.b_fn(p): the transitive edge.
    "BootA": [{"binder": _binder("bootlib", "BootA", "a_fn"),
               "rhs": _closure_fn(
                   _app(_gid("bootlib", "BootB", "b_fn"),
                        [_vararg("x")]))}],
    # Main.main_fn(q) = BootA.a_fn(q): direct edge only.
    # Main.main_ghost_call(q) = Ghost.G.g_fn(q) and
    # Main.main_ghost_value() = Ghost.G.g_fn(): genuinely missing module
    # in both the call and the value-use positions.
    "Main": [{"binder": _binder("main", "Main", "main_fn"),
              "rhs": _closure_fn(
                  _app(_gid("bootlib", "BootA", "a_fn"),
                       [_vararg("x")]))},
             {"binder": _binder("main", "Main", "main_ghost_call"),
              "rhs": _closure_fn(
                  _app(_gid("ghostlib", "Ghost", "g_fn"),
                       [_vararg("x")]))},
             {"binder": _binder("main", "Main", "main_ghost_value"),
              "rhs": _closure_fn(
                  _app(_gid("ghostlib", "Ghost", "g_fn"), []),
                  argname="y")}],
    # Decoy is never referenced by any fixture document.
    "Decoy": [{"binder": _binder("bootlib", "Decoy", "decoy_fn"),
               "rhs": _closure_fn(_app(_lid("x"), []))}],
}

_IMPORTS = {
    "BootA": [("BootB", _HASH["BootB"])],
    "BootB": [],
    "Main": [("BootA", _HASH["BootA"])],
    "Decoy": [],
}

_UNITS = {"BootA": "bootlib", "BootB": "bootlib", "Main": "main",
          "Decoy": "bootlib"}


def write_fixture_docs(directory: Path) -> dict:
    """Write the chain/direct/ghost/decoy fixture and return {name: path}."""
    out = {}
    for name in ("BootA", "BootB", "Main", "Decoy"):
        doc = _doc(_UNITS[name], name, _HASH[name], _IMPORTS[name],
                   _BINDERS[name])
        path = directory / f"{name}.jstg.json"
        path.write_text(_compact(doc))
        out[name] = path
    return out


class SourcePinsTest(unittest.TestCase):
    """No-toolchain legs: the defect, the fix, and the soundness wording."""

    def test_regression_w43_shapes_pinned(self):
        # The W43 "link refused" set (directive says 10; the perf JSON
        # ground truth is 11 link-refused blockers, 7 naming a bootlib
        # unit directly and 4 home-cascade entries whose roots name one.
        self.assertEqual(len(W43_SHAPES), 11)
        bootlib = [s for s in W43_SHAPES if s[2] is not None]
        self.assertEqual(len(bootlib), 7)
        units = {s[2] for s in bootlib}
        self.assertEqual(units, {"base-4.22.0.0", "bytestring-0.12.2.0",
                                "containers-0.8"})

    def test_regression_transitive_close_pinned(self):
        # The loader fix: fixpoint over reference documents' own refs.
        text = MAIN_JAVA.read_text()
        self.assertIn("Note [Reference documents close transitively]", text)
        self.assertIn("referencedModules(entry.getValue())", text)
        self.assertIn("loadReferencePaths(wanted)", text)
        # Argv order still decides the returned map order.
        self.assertIn("for (Path rp : refs)", text)

    def test_regression_campaign_ensures_closure(self):
        # The campaign lane restores the frozen program before linking.
        text = RUN_NOFIB.read_text()
        self.assertIn("from build_testsuite_closure import "
                      "ensure_testsuite_closure", text)
        self.assertIn("ensure_testsuite_closure(BUILD_ROOT)", text)

    def test_positive_selection_predicate_kept(self):
        # Direct references + custom filenames still select; genuinely
        # unreferenced documents still never load.
        text = MAIN_JAVA.read_text()
        self.assertIn("needed.contains(module)", text)
        self.assertIn("module == null || needed.contains(module)", text)
        self.assertIn("referencedModules", text)

    def test_negative_refusal_soundness_kept(self):
        # Fail-closed wording is untouched at its true homes: the
        # Admission verdict text and the Linker/WiredImage reach
        # diagnostic that the packager surfaces.
        self.assertIn("which is not in the program",
                      ADMISSION_JAVA.read_text())
        self.assertIn("is refused: ", LINKER_JAVA.read_text())
        wired = (REPO / "jvm/rts/src/ghcjvm/rts/WiredImage.java").read_text()
        self.assertIn("ghc-jvm: link refused: ", wired)

    def test_negative_run_nofib_left_untouched_elsewhere(self):
        # The fix neither weakens link-refused soundness nor special-cases
        # any benchmark: no benchmark name may appear in the loader.
        text = MAIN_JAVA.read_text()
        for shape in W43_SHAPES:
            self.assertNotIn(shape[0], text)


_PROBE_JAVA = """\
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class BootlibLinkProbe {
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);
    String mode = args[1];
    List<Path> refs = new ArrayList<>();
    Path mainP = null;
    List<Path> listing = new ArrayList<>();
    try (var stream = Files.list(dir)) {
      for (Path p : stream.toList()) {
        listing.add(p);
      }
    }
    listing.sort(null);
    for (Path p : listing) {
      String name = p.getFileName().toString();
      if (name.equals("Main.jstg.json")) {
        mainP = p;
      } else if (name.endsWith(".jstg.json") || name.endsWith(".json")) {
        refs.add(p);
      }
    }
    if (mainP == null) {
      throw new IllegalStateException("no Main.jstg.json in " + dir);
    }
    Doc mainDoc = Reader.read(Files.readAllBytes(mainP));
    try {
      Map<Path, Doc> loaded =
          Main.loadReferenceDocs(refs, List.of(mainDoc));
      List<String> names = new ArrayList<>();
      for (Doc d : loaded.values()) {
        names.add(d.module());
      }
      System.out.println("loaded=" + names);
      if (mode.equals("program")) {
        Map<String, Doc> program = new LinkedHashMap<>();
        program.put(mainDoc.module(), mainDoc);
        for (Doc d : loaded.values()) {
          program.put(d.module(), d);
        }
        Admission admission = Admission.forFrozenProgram(program);
        for (Doc d : program.values()) {
          for (Jstg.Item item : d.bindings()) {
            if (item instanceof Jstg.BindGroup g) {
              for (Jstg.Bind b : g.binds()) {
                Admission.Verdict v = admission.admitBind(d, b);
                List<String> refKeys = new ArrayList<>(v.refs());
                refKeys.sort(null);
                System.out.println("verdict\\t" + v.id().key()
                    + "\\t" + v.refusal() + "\\t[" + String.join(",", refKeys) + "]");
              }
            }
          }
        }
      } else {
        System.out.println("mode=" + mode);
      }
    } catch (ghcjvm.rts.Json.Refused refused) {
      System.out.println("LOAD_REFUSED: " + refused.getMessage());
    }
  }
}
"""


def _have_java_toolchain(root: Path) -> bool:
    return (
        shutil.which("java") is not None
        and shutil.which("javac") is not None
        and (root / ".build/jvm/compiler").is_dir()
        and (root / ".build/jvm/rts").is_dir()
    )


def _run(cmd, cwd, timeout_s):
    proc = subprocess.run(
        [str(c) for c in cmd],
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        text=True,
    )
    return proc.returncode, proc.stdout


class LiveLinkProbeTest(unittest.TestCase):
    """Toolchain legs: transitive inclusion admits, ghosts refuse closed."""

    def _probe_dir(self, tmp: Path) -> Path:
        probe_src = tmp / "probesrc" / "ghcjvm" / "compiler"
        probe_src.mkdir(parents=True, exist_ok=True)
        (probe_src / "BootlibLinkProbe.java").write_text(_PROBE_JAVA)
        classes = tmp / "probeclasses"
        classes.mkdir(parents=True, exist_ok=True)
        code, out = _run(
            ["javac", "-nowarn",
             "-cp", f"{REPO}/.build/jvm/compiler:{REPO}/.build/jvm/rts",
             "-d", str(classes),
             str(probe_src / "BootlibLinkProbe.java")],
            REPO, 300)
        self.assertEqual(code, 0, msg=out)
        return classes

    def _probe(self, tmp: Path, docs: Path, mode: str) -> str:
        classes = self._probe_dir(tmp)
        code, out = _run(
            ["java",
             "-cp",
             f"{classes}:{REPO}/.build/jvm/compiler:{REPO}/.build/jvm/rts",
             "ghcjvm.compiler.BootlibLinkProbe", str(docs), mode],
            REPO, 300)
        self.assertEqual(code, 0, msg=out)
        return out

    def _fixture(self, tmp: Path) -> Path:
        docs = tmp / "docs"
        docs.mkdir(parents=True, exist_ok=True)
        write_fixture_docs(docs)
        return docs

    def _verdicts(self, out: str) -> dict:
        # Probe lines are TAB-separated: verdict, key, refusal, refs.
        # Keys are the documents' own compact identity JSON.
        verdicts = {}
        for line in out.splitlines():
            if not line.startswith("verdict\t"):
                continue
            _, key, refusal, refs = line.split("\t")
            verdicts[key] = {"refusal": refusal, "refs": refs}
        return verdicts

    def _by_name(self, verdicts: dict, module: str, name: str) -> dict:
        hits = [v for k, v in verdicts.items()
                if f'"module":"{module}"' in k and f'"name":"{name}"' in k]
        self.assertEqual(len(hits), 1,
                         msg=f"expected one {module}.{name} verdict")
        return hits[0]

    def test_regression_transitive_ref_loads_and_admits(self):
        if not _have_java_toolchain(REPO):
            self.skipTest("needs java/javac and built jvm classes")
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            out = self._probe(tmp, self._fixture(tmp), "program")
            # BootB is named only by BootA: the old single-level loader
            # left it out and BootA.a_fn refused with the byte-identical
            # W43 diagnostic. The transitive fix loads it.
            self.assertIn("loaded=[BootA, BootB]", out)
            verdicts = self._verdicts(out)
            main = self._by_name(verdicts, "Main", "main_fn")
            boota = self._by_name(verdicts, "BootA", "a_fn")
            bootb = self._by_name(verdicts, "BootB", "b_fn")
            self.assertEqual(main["refusal"], "null")
            self.assertIn('"module":"BootA","name":"a_fn"',
                          main["refs"])
            self.assertEqual(boota["refusal"], "null")
            self.assertIn('"module":"BootB","name":"b_fn"',
                          boota["refs"])
            self.assertEqual(bootb["refusal"], "null")

    def test_positive_no_overload_decoy_skipped(self):
        if not _have_java_toolchain(REPO):
            self.skipTest("needs java/javac and built jvm classes")
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            out = self._probe(tmp, self._fixture(tmp), "program")
            # Decoy is genuinely unreferenced: still never loads.
            loaded = out.splitlines()[0]
            self.assertNotIn("Decoy", loaded)

    def test_negative_ghost_refused_fail_closed(self):
        if not _have_java_toolchain(REPO):
            self.skipTest("needs java/javac and built jvm classes")
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            out = self._probe(tmp, self._fixture(tmp), "program")
            verdicts = self._verdicts(out)
            # Both the call and the value-use shapes fail closed with
            # the exact soundness wording and no refs edge.
            call = self._by_name(verdicts, "Main", "main_ghost_call")
            self.assertIn("call of ", call["refusal"])
            self.assertIn("which is not in the program", call["refusal"])
            self.assertIn("Ghost", call["refusal"])
            self.assertEqual(call["refs"], "[]")
            value = self._by_name(verdicts, "Main", "main_ghost_value")
            self.assertIn("not in the program", value["refusal"])
            self.assertIn("Ghost", value["refusal"])
            self.assertEqual(value["refs"], "[]")

    def test_negative_corrupt_ref_fails_loud(self):
        if not _have_java_toolchain(REPO):
            self.skipTest("needs java/javac and built jvm classes")
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            docs = self._fixture(tmp)
            # A custom filename always loads, so corrupt bytes there
            # must fail the load loudly instead of being skipped.
            (docs / "custom-blob.json").write_text("{not json")
            out = self._probe(tmp, docs, "load")
            self.assertIn("LOAD_REFUSED", out)


def _snapshot_docs(root: Path) -> Path:
    return root / ".build/boot-archive/docs"


def _closure_dir(root: Path) -> Path:
    return root / ".build/testsuite-closure"


def _have_realcorpus(root: Path):
    frontend = (root / ".build/boot-archive/frontend/bin/ghc-jvm-frontend")
    docs = _snapshot_docs(root)
    if not (frontend.is_file() and docs.is_dir()):
        return None
    if not any(docs.glob("*.jstg.json")):
        return None
    if not Path("/tmp/nofib/shootout/binary-trees/Main.hs").is_file():
        return None
    return frontend


class RealCorpusTest(unittest.TestCase):
    """Real-pipeline legs: NoFib -O1 shapes resolve when included."""

    def test_positive_binarytrees_names_bootlib_spec(self):
        frontend = _have_realcorpus(REPO)
        if frontend is None:
            self.skipTest("needs frontend, snapshot docs, nofib sources")
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jstg = tmp / "jstg"
            obj = tmp / "obj"
            jstg.mkdir()
            obj.mkdir()
            code, out = _run(
                [str(frontend), "--jstg-out", str(jstg), "-no-link",
                 "-outputdir", str(obj), "-O1",
                 "/tmp/nofib/shootout/binary-trees/Main.hs"],
                tmp, 600)
            self.assertEqual(code, 0, msg=out)
            mains = list(jstg.glob("Main.jstg.json"))
            self.assertEqual(len(mains), 1)
            doc = json.loads(mains[0].read_text())
            seen = set()

            def walk(x):
                if isinstance(x, dict):
                    if (isinstance(x.get("module"), str)
                            and isinstance(x.get("name"), str)):
                        seen.add(x["module"])
                    for v in x.values():
                        walk(v)
                elif isinstance(x, list):
                    for v in x:
                        walk(v)

            walk(doc.get("bindings"))
            # The W43 caller references the bootlib specialization with
            # its defining-unit identity (not a home-local copy).
            self.assertIn("Text.Printf", seen)

    def test_regression_binarytrees_links_when_closure_present(self):
        frontend = _have_realcorpus(REPO)
        if frontend is None:
            self.skipTest("needs frontend, snapshot docs, nofib sources")
        printf = _closure_dir(REPO) / "Text.Printf.jstg.json"
        base_printf = _closure_dir(REPO) / "base-4.22.0.0_Text.Printf.jstg.json"
        closure_doc = (printf if printf.is_file() else
                       base_printf if base_printf.is_file() else None)
        if closure_doc is None:
            self.skipTest("needs the pre-exported Text.Printf closure doc")
        if not _have_java_toolchain(REPO):
            self.skipTest("needs java/javac and built jvm classes")
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jstg = tmp / "jstg"
            obj = tmp / "obj"
            jstg.mkdir()
            obj.mkdir()
            code, out = _run(
                [str(frontend), "--jstg-out", str(jstg), "-no-link",
                 "-outputdir", str(obj), "-O1",
                 "/tmp/nofib/shootout/binary-trees/Main.hs"],
                tmp, 600)
            self.assertEqual(code, 0, msg=out)
            stage = tmp / "stage"
            stage.mkdir()
            for doc in _snapshot_docs(REPO).glob("*.jstg.json"):
                (stage / doc.name).symlink_to(doc)
            (stage / closure_doc.name).symlink_to(closure_doc)
            (stage / "Main.jstg.json").symlink_to(
                jstg / "Main.jstg.json")
            classes_dir = tmp / "probeclasses"
            classes_dir.mkdir()
            src = tmp / "probesrc" / "ghcjvm" / "compiler"
            src.mkdir(parents=True)
            (src / "BootlibLinkProbe.java").write_text(_PROBE_JAVA)
            code, out = _run(
                ["javac", "-nowarn",
                 "-cp", f"{REPO}/.build/jvm/compiler:"
                        f"{REPO}/.build/jvm/rts",
                 "-d", str(classes_dir),
                 str(src / "BootlibLinkProbe.java")],
                REPO, 300)
            self.assertEqual(code, 0, msg=out)
            code, out = _run(
                ["java", "-cp",
                 f"{classes_dir}:{REPO}/.build/jvm/compiler:"
                 f"{REPO}/.build/jvm/rts",
                 "ghcjvm.compiler.BootlibLinkProbe", str(stage),
                 "program"],
                REPO, 600)
            self.assertEqual(code, 0, msg=out)
            # The exact W43 caller is admitted once the defining
            # document joins the program: included, not refused.
            wloop = [line for line in out.splitlines()
                     if '"name":"$w$wloop"' in line]
            self.assertTrue(wloop, msg=out[-2000:])
            self.assertIn("\tnull\t", wloop[0])


if __name__ == "__main__":
    unittest.main()


