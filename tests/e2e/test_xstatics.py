# SPDX-License-Identifier: Apache-2.0
"""X-statics: static constructors with function and CAF fields (XS-C2..C5).

Static constructors whose fields name functions (dictionaries, `box =
Box inc`) or CAFs, across modules and inside one module, link through the
one post-instance fill pass (XS-OD-1). Intra-module constructor cycles
(`xs = 1 : xs`) link via final-after-link holders (XS-OD-2); pointer
identity sees through holders (XS-OD-3).

These run the frontend, the compiler and the launcher directly, without
the driver or the validator, so a failure points at the compiler or the
runtime (the ``test_tl9.py`` pattern). Native differentials run under the
pinned 9.14 oracle from ``artifacts/native-ghc/manifest.json``.

Failing-first order: q1 (XS-C2 function field across modules, `12`/`12`).
"""
from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
import build_root_guard  # noqa: E402
FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "xstatics"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def oracle_ghc() -> Path:
    path = json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"]
    return Path(path) / "bin" / "ghc"


def compile_program(work: Path, sources: list[Path], level: str,
                    extra: tuple[Path, ...] = ()) -> tuple[subprocess.CompletedProcess, Path, Path]:
    """Frontend then compiler. Returns the compiler's result, the JAR path and the document directory.

    `extra` files (e.g. an `.hs-boot`) are staged beside the sources but are
    not passed as frontend targets.
    """
    src, docs = work / "src", work / "jstg"
    src.mkdir(parents=True)
    for s in sources:
        shutil.copy(s, src / s.name)
    for s in extra:
        shutil.copy(s, src / s.name)
    fe = procgroup.run([str(FRONTEND), "--jstg-out", str(docs), level, "-no-link", "-outputdir", str(work / "ghc"),
                         *[s.name for s in sources]], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if fe.returncode != 0:
        raise AssertionError(f"frontend failed:\n{fe.stderr}")
    jar = work / "program.jar"
    c = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]), "ghcjvm.compiler.Main",
                        "--jar", str(jar), *sorted(str(p) for p in docs.glob("*.jstg.json"))],
                       capture_output=True, text=True, timeout=TIMEOUT)
    return c, jar, docs


def launch(jar: Path, entry: str, n: str, *options: str) -> subprocess.CompletedProcess:
    return procgroup.run([java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main", *options, str(jar), entry, n],
                          capture_output=True, text=True, timeout=TIMEOUT)


def con_rhs_of(docs: Path, module: str, name: str) -> dict:
    """The `con` RHS of a named top-level binding."""
    doc = json.loads((docs / f"{module}.jstg.json").read_text(encoding="utf-8"))
    for item in doc["bindings"]:
        if item.get("kind") != "bind":
            continue
        for bind in item["binds"]:
            if bind["binder"]["id"].get("name") == name:
                rhs = bind["rhs"]
                if rhs.get("kind") != "con":
                    raise AssertionError(f"{module}.{name} is not a static constructor: {rhs.get('kind')}")
                return rhs
    raise AssertionError(f"{module} no longer binds {name}")


def assert_con_shape(test: unittest.TestCase, rhs: dict, what: str, con: str, args: int) -> list[dict]:
    """Assert `<name> = <con> <args>` with the expected constructor and arity."""
    test.assertEqual(rhs["con"].get("name"), con, f"{what} builds {rhs['con']}, not {con}")
    got = rhs.get("args") or []
    test.assertEqual(len(got), args, f"{what} has {len(got)} args, not {args}: {rhs}")
    return got


def native_output(sources: list[Path], level: str) -> bytes:
    """Build the fixture's native harness with the pinned oracle and run it."""
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        for s in sources:
            shutil.copy(s, work / s.name)
        build = procgroup.run([str(oracle_ghc()), "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"],
                              cwd=work, capture_output=True, text=True, timeout=TIMEOUT)
        if build.returncode != 0:
            raise AssertionError(f"oracle build failed:\n{build.stderr}")
        run = procgroup.run([str(work / "prog")], cwd=work, capture_output=True, text=False, timeout=TIMEOUT)
        if run.returncode != 0:
            raise AssertionError(f"native run exited {run.returncode}:\n{run.stderr!r}")
        return run.stdout


class FunctionFieldAcrossModules(unittest.TestCase):
    def test_q1_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q01" / "D.hs", FIXTURES / "Q01" / "E.hs",
                                     FIXTURES / "Q01" / "Main.hs"], level)
                self.assertEqual(out, b"12\n")

    def test_q1_jvm_prints_12(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q01" / "D.hs", FIXTURES / "Q01" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "box")
                args = assert_con_shape(self, rhs, "D.box", "Box", 1)
                self.assertEqual((args[0].get("var") or {}).get("name"), "inc",
                                 f"D.box field is not inc: {args}")
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "12\n")


class CafFieldAcrossModules(unittest.TestCase):
    def test_q2_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs",
                                     FIXTURES / "Q02" / "Main.hs"], level)
                self.assertEqual(out, b"60\n")

    def test_q2_jvm_prints_60(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "box")
                args = assert_con_shape(self, rhs, "D.box", "B", 1)
                self.assertEqual((args[0].get("var") or {}).get("name"), "k",
                                 f"D.box field is not k: {args}")
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "60\n")


class DictionaryStatics(unittest.TestCase):
    def test_q3_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q03" / "D.hs", FIXTURES / "Q03" / "E.hs",
                                     FIXTURES / "Q03" / "Main.hs"], level)
                self.assertEqual(out, b"12\n")

    def test_q3_jvm_prints_12(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q03" / "D.hs", FIXTURES / "Q03" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "12\n")

    def test_q5_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q05" / "D.hs", FIXTURES / "Q05" / "E.hs",
                                     FIXTURES / "Q05" / "Main.hs"], level)
                self.assertEqual(out, b"22\n")

    def test_q5_jvm_prints_22(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q05" / "D.hs", FIXTURES / "Q05" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "22\n")


class CafIdentity(unittest.TestCase):
    def test_q8_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs",
                                     FIXTURES / "Q08" / "Main.hs"], level)
                self.assertEqual(out, b"1\n")

    def test_q8_jvm_prints_1(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "1\n")


def read_manifest(jar: Path, entry: str) -> dict:
    with zipfile.ZipFile(jar) as z:
        return json.loads(z.read(entry))


def edited_jar(jar: Path, out: Path, entry: str, edit) -> Path:
    """A copy of `jar` with `edit` applied to the link manifest `entry`."""
    with zipfile.ZipFile(jar) as z:
        entries = [(info, z.read(info.filename)) for info in z.infolist()]
    with zipfile.ZipFile(out, "w") as z:
        for info, data in entries:
            if info.filename == entry:
                manifest = json.loads(data)
                edit(manifest)
                data = json.dumps(manifest, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode()
            z.writestr(info, data)
    return out


def named(items: list[dict], name: str) -> dict:
    [item] = [i for i in items if i["id"].get("name") == name]
    return item


def javap_init(jar: Path, class_name: str) -> list[str]:
    """Instruction lines of the `<init>` method from `javap -c -p`."""
    home = os.environ.get("JAVA_HOME")
    tool = str(Path(home) / "bin" / "javap") if home else "javap"
    r = procgroup.run([tool, "-c", "-p", "-classpath", str(jar), class_name],
                      capture_output=True, text=True, timeout=300)
    if r.returncode != 0:
        raise AssertionError(r.stderr)
    body: list[str] = []
    in_init = False
    for line in r.stdout.splitlines():
        if re.match(rf"^  (?:public )?{re.escape(class_name)}\(.*\);$", line):
            in_init = True
        elif re.match(r"^  \S", line):
            in_init = False
        elif in_init and re.match(r"^\s+\d+: ", line):
            body.append(line.strip())
    if not body:
        raise AssertionError(f"no <init> found for {class_name}")
    return body


class ManifestContract(unittest.TestCase):
    """The compiler emits static_defs whose `binding` args name function/CAF/static bindings (XS-7)."""

    def assert_binding_arg_to_kind(self, jar: Path, manifest_entry: str, static: str, target: str, kind: str) -> None:
        m = read_manifest(jar, manifest_entry)
        d = named(m["static_defs"], static)
        kinds = {b["id"].get("name"): b.get("kind") for b in m["bindings"]}
        found = [(a.get("kind"), (a.get("static") or {}).get("name"))
                 for a in d["args"] if isinstance(a.get("static"), dict)]
        self.assertIn(("binding", target), found, f"{static} args: {found}")
        self.assertEqual(kinds.get(target), kind, f"{target} kind: {kinds.get(target)}")

    def test_q1_box_names_function_inc(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [FIXTURES / "Q01" / "D.hs", FIXTURES / "Q01" / "E.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                self.assert_binding_arg_to_kind(jar, "hs/main/D.link.json", "box", "inc", "function")

    def test_q2_box_names_caf_k(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                self.assert_binding_arg_to_kind(jar, "hs/main/D.link.json", "box", "k", "caf")

    def test_q3_q5_dictionaries_name_functions(self) -> None:
        for q in ("Q03", "Q05"):
            for level in LEVELS:
                with self.subTest(q=q, level=level), tempfile.TemporaryDirectory() as tmp:
                    c, jar, _ = compile_program(Path(tmp), [FIXTURES / q / "D.hs", FIXTURES / q / "E.hs"], level)
                    self.assertEqual(c.returncode, 0, c.stderr)
                    m = read_manifest(jar, "hs/main/D.link.json")
                    kinds = {json.dumps(b["id"], sort_keys=True): b.get("kind") for b in m["bindings"]}
                    function_fields = [
                        (d["id"].get("name"), (a.get("static") or {}).get("name"))
                        for d in m["static_defs"] for a in d["args"]
                        if a.get("kind") == "binding" and isinstance(a.get("static"), dict)
                        and kinds.get(json.dumps(a["static"], sort_keys=True)) == "function"]
                    self.assertTrue(function_fields, f"{q} {level}: no static_def names a function")


class TamperNegatives(unittest.TestCase):
    def compile_q2(self, tmp: str) -> tuple[Path, Path]:
        c, jar, _ = compile_program(Path(tmp), [FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs"], "-O0")
        self.assertEqual(c.returncode, 0, c.stderr)
        return jar, Path(tmp)

    def test_flavor_mismatch_names_both_sides(self) -> None:
        """XS-3: a `binding` arg naming an addr binding is refused, quoting field and target kind."""
        with tempfile.TemporaryDirectory() as tmp:
            jar, work = self.compile_q2(tmp)
            addr_id = named(read_manifest(jar, "hs/main/D.link.json")["bindings"], "$trModule1")["id"]

            def edit(m: dict) -> None:
                box = named(m["static_defs"], "box")
                box["args"][0] = {"static": addr_id, "kind": "binding"}
                named(m["bindings"], "box")["refs"].append(addr_id)

            bad = edited_jar(jar, work / "tampered.jar", "hs/main/D.link.json", edit)
            r = launch(bad, "E.entry", "5")
            self.assertEqual(r.returncode, 3, r.stderr)
            self.assertIn("static D.box names D.$trModule1", r.stderr)
            self.assertIn("binds it as addr", r.stderr)
            self.assertEqual(r.stdout, "")

    def test_cross_unit_field_is_unavailable(self) -> None:
        """XS-8: a static field naming a binding from another unit is refused."""
        with tempfile.TemporaryDirectory() as tmp:
            jar, work = self.compile_q2(tmp)
            foreign = dict(named(read_manifest(jar, "hs/main/D.link.json")["bindings"], "k")["id"])
            foreign["unit"] = "ghc-internal"
            foreign["module"] = "GHC.Internal.Types"

            def edit(m: dict) -> None:
                named(m["static_defs"], "box")["args"][0] = {"static": foreign, "kind": "binding"}

            bad = edited_jar(jar, work / "tampered.jar", "hs/main/D.link.json", edit)
            r = launch(bad, "E.entry", "5")
            self.assertEqual(r.returncode, 3, r.stderr)
            self.assertIn("static D.box refers to an unavailable static", r.stderr)
            self.assertEqual(r.stdout, "")

    def test_refused_target_is_refused_at_reach(self) -> None:
        """XS-10: a static field naming a refused binding is refused with the reason."""
        with tempfile.TemporaryDirectory() as tmp:
            jar, work = self.compile_q2(tmp)
            refused_id = named(read_manifest(jar, "hs/main/D.link.json")["bindings"], "$tcB")["id"]

            def edit(m: dict) -> None:
                box = named(m["static_defs"], "box")
                box["args"][0] = {"static": refused_id, "kind": "binding"}
                named(m["bindings"], "box")["refs"].append(refused_id)

            bad = edited_jar(jar, work / "tampered.jar", "hs/main/D.link.json", edit)
            r = launch(bad, "E.entry", "5")
            self.assertEqual(r.returncode, 3, r.stderr)
            self.assertIn("reachable binding D.$tcB is refused", r.stderr)
            self.assertEqual(r.stdout, "")

    def test_cross_module_constructor_cycle_stays_refused(self) -> None:
        """SCC-D3: the q11 cycle with `c` moved to module E is refused.

        Intra-module cycles link (XS-OD-2); a cycle with a cross-module
        edge stays refused as target-defined behaviour until Goal 0006.
        """
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            c, jar, _ = compile_program(work, [FIXTURES / "Q11" / "D.hs", FIXTURES / "Q11" / "E.hs"], "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            d = read_manifest(jar, "hs/main/D.link.json")
            c_id = dict(named(d["bindings"], "c")["id"])
            moved_id = dict(c_id, module="E")
            c_def = named(d["static_defs"], "c")

            def edit_d(m: dict) -> None:
                m["bindings"] = [b for b in m["bindings"] if b["id"].get("name") != "c"]
                m["static_defs"] = [s for s in m["static_defs"] if s["id"].get("name") != "c"]
                b_def = named(m["static_defs"], "b")
                b_def["args"][1] = {"static": moved_id, "kind": "binding"}
                b_bind = named(m["bindings"], "b")
                b_bind["refs"] = [moved_id if r == c_id else r for r in b_bind["refs"]]

            def edit_e(m: dict) -> None:
                m["bindings"].append({"id": moved_id, "kind": "static",
                                      "refs": [r for r in named(d["bindings"], "c")["refs"]]})
                m["static_defs"].append({"id": moved_id, "con": c_def["con"], "args": c_def["args"]})

            mid = edited_jar(jar, work / "mid.jar", "hs/main/D.link.json", edit_d)
            bad = edited_jar(mid, work / "tampered.jar", "hs/main/E.link.json", edit_e)
            r = launch(bad, "E.entry", "5")
            self.assertEqual(r.returncode, 3, r.stderr)
            self.assertIn("cyclic top-level constructors: D.b", r.stderr)
            self.assertEqual(r.stdout, "")


class GenuineCrossModuleCycle(unittest.TestCase):
    """XF-1: a genuine cross-module constructor cycle (hs-boot) stays refused.

    SCC-D3 under XS-OD-2: intra-module cycles link, but a cycle with a
    cross-module edge stays refused as target-defined behaviour. Unlike
    TamperNegatives.test_cross_module_constructor_cycle_stays_refused,
    which forges the edge by editing manifests, Q18 is genuine GHC
    sources (D <-> E via E.hs-boot): the pinned oracle builds and runs
    it (7/7), while the JVM refuses it at link at both levels. This is
    the counted cyclic-constructor negative replacing retired N05Cycle;
    the standing total (REFUSALS + 1) is pinned by
    test_execution.StandingNegativeTotal.
    """

    SOURCES = [FIXTURES / "Q18" / "D.hs", FIXTURES / "Q18" / "E.hs"]
    BOOT = (FIXTURES / "Q18" / "E.hs-boot",)

    def test_native_builds_and_runs_7(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([*self.SOURCES, *self.BOOT, FIXTURES / "Q18" / "Main.hs"], level)
                self.assertEqual(out, b"7\n")

    def test_jvm_refuses_at_link(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), self.SOURCES, level, extra=self.BOOT)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("cyclic top-level constructors: E.ys", r.stderr)
                self.assertEqual(r.stdout, "")


class ResidualRefusal(unittest.TestCase):
    def test_label_retarget_is_a_typed_refusal_in_link_and_link_only(self) -> None:
        """XS-3 residual: k's manifest label retargeted at sumTo's FUNCTION info.

        plan() cannot see it (labels resolve against code); the fill refuses
        with a typed refusal. --link-only refuses too, so the fill runs on
        both paths (m4 shape).
        """
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            c, jar, _ = compile_program(work, [FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs"], "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            fun_label = named(read_manifest(jar, "hs/main/D.link.json")["bindings"], "sumTo")["label"]

            def edit(m: dict) -> None:
                named(m["bindings"], "k")["label"] = fun_label

            bad = edited_jar(jar, work / "tampered.jar", "hs/main/D.link.json", edit)
            for options in ((), ("--link-only",)):
                with self.subTest(options=options):
                    r = launch(bad, "E.entry", "5", *options)
                    self.assertEqual(r.returncode, 3, r.stderr)
                    self.assertIn("labels a FUNCTION info, not a THUNK", r.stderr)
                    self.assertEqual(r.stdout, "")

    def test_link_only_accepts_q1(self) -> None:
        """Control: --link-only links q1 (the fill runs and succeeds)."""
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [FIXTURES / "Q01" / "D.hs", FIXTURES / "Q01" / "E.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5", "--link-only")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "")


class CafKeyEquality(unittest.TestCase):
    def test_constructor_emits_the_linker_defining_key(self) -> None:
        """XS-6/A82-1: <init>'s putIfAbsent key is `module + '.' + canonical(id)` (string equality)."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            c, jar, _ = compile_program(work, [FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs"], "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            kid = named(read_manifest(jar, "hs/main/D.link.json")["bindings"], "k")["id"]
            expected = "D." + json.dumps(kid, sort_keys=True, separators=(",", ":"))
            body = javap_init(jar, "hs.main.D")
            ldc_strings = [line for line in body if "ldc" in line and "String D.{" in line]
            self.assertEqual(len(ldc_strings), 1, body)
            rendered = ldc_strings[0].split("String ", 1)[1]
            self.assertEqual(rendered.encode().decode("unicode_escape"), expected)


class InitNeverReadsStatics(unittest.TestCase):
    def test_init_writes_but_never_reads_statics_slots(self) -> None:
        """The R3 <init> invariant: no aaload in <init> reads the statics array; infos loads only."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            c, jar, _ = compile_program(work, [FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs"], "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            for class_name in ("hs.main.D", "hs.main.E"):
                with self.subTest(class_name=class_name):
                    body = javap_init(jar, class_name)
                    for i, line in enumerate(body):
                        if "getfield" in line and "Field statics" in line:
                            self.fail(f"<init> reads its statics field: {line}")
                        if re.search(r"\baaload\b", line):
                            window = body[max(0, i - 4):i]
                            self.assertTrue(any("Field infos" in w for w in window),
                                            f"<init> aaload without an infos source: {window + [line]}")


def assert_self_loop(test: unittest.TestCase, rhs: dict, what: str, name: str, positions: list[int]) -> None:
    """Assert the con RHS names its own binder in the given argument positions."""
    args = rhs.get("args") or []
    for i in positions:
        var = (args[i].get("var") or {}) if i < len(args) else {}
        test.assertEqual(var.get("name"), name, f"{what} arg {i} is not a self reference: {args}")


def assert_static_tail(test: unittest.TestCase, rhs: dict, what: str, name: str) -> None:
    """Assert the con RHS names the given static in its trailing (reference) argument."""
    args = rhs.get("args") or []
    var = (args[1].get("var") or {}) if len(args) > 1 else {}
    test.assertEqual(var.get("name"), name, f"{what} tail is not {name}: {args}")


class IntraModuleCycles(unittest.TestCase):
    def test_q4_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q04" / "D.hs", FIXTURES / "Q04" / "E.hs",
                                     FIXTURES / "Q04" / "Main.hs"], level)
                self.assertEqual(out, b"15\n")

    def test_q4_jvm_prints_15(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q04" / "D.hs", FIXTURES / "Q04" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "xs")
                assert_con_shape(self, rhs, "D.xs", "Cons", 2)
                assert_self_loop(self, rhs, "D.xs", "xs", [1])
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "15\n")

    def test_q6_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q06" / "D.hs", FIXTURES / "Q06" / "E.hs",
                                     FIXTURES / "Q06" / "Main.hs"], level)
                self.assertEqual(out, b"7\n")

    def test_q6_jvm_prints_7(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q06" / "D.hs", FIXTURES / "Q06" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "xs")
                args = assert_con_shape(self, rhs, "D.xs", ":", 2)
                assert_self_loop(self, rhs, "D.xs", "xs", [1])
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "7\n")

    def test_q7_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q07" / "D.hs", FIXTURES / "Q07" / "E.hs",
                                     FIXTURES / "Q07" / "Main.hs"], level)
                self.assertEqual(out, b"12\n")

    def test_q7_jvm_prints_12(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q07" / "D.hs", FIXTURES / "Q07" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "xs")
                assert_con_shape(self, rhs, "D.xs", "C", 2)
                assert_self_loop(self, rhs, "D.xs", "xs", [1])
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "12\n")


class StrictFieldCycle(unittest.TestCase):
    def test_q10_native_O0(self) -> None:
        out = native_output([FIXTURES / "Q10" / "D.hs", FIXTURES / "Q10" / "E.hs",
                             FIXTURES / "Q10" / "Main.hs"], "-O0")
        self.assertEqual(out, b"11\n")

    def test_q10_native_O1_recorded_loop(self) -> None:
        """Recorded only (XR-2(c)): -O1 STG is `t = \\u [] t`, native raises <<loop>>. Not claimed here."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for s in (FIXTURES / "Q10" / "D.hs", FIXTURES / "Q10" / "E.hs", FIXTURES / "Q10" / "Main.hs"):
                shutil.copy(s, work / s.name)
            build = procgroup.run([str(oracle_ghc()), "--make", "-O1", "-outputdir", "out", "-o", "prog", "Main.hs"],
                                  cwd=work, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(build.returncode, 0, build.stderr)
            run = procgroup.run([str(work / "prog")], cwd=work, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertNotEqual(run.returncode, 0)
            self.assertIn("<<loop>>", run.stderr)

    def test_q10_jvm_O0_prints_11(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q10" / "D.hs", FIXTURES / "Q10" / "E.hs"], "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            rhs = con_rhs_of(docs, "D", "t")
            assert_con_shape(self, rhs, "D.t", "T", 2)
            assert_self_loop(self, rhs, "D.t", "t", [1])
            r = launch(jar, "E.entry", "5")
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertEqual(r.stdout, "11\n")

    def test_q10_jvm_O1_recorded_loop(self) -> None:
        """Recorded (XC-8): JVM -O1 raises <<loop>> (rc 1), matching native. Parity pin."""
        with tempfile.TemporaryDirectory() as tmp:
            c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q10" / "D.hs", FIXTURES / "Q10" / "E.hs"], "-O1")
            self.assertEqual(c.returncode, 0, c.stderr)
            r = launch(jar, "E.entry", "5")
            self.assertEqual(r.returncode, 1, r.stderr)
            self.assertIn("<<loop>>", r.stderr)


class MultiMemberCycle(unittest.TestCase):
    def test_q11_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q11" / "D.hs", FIXTURES / "Q11" / "E.hs",
                                     FIXTURES / "Q11" / "Main.hs"], level)
                self.assertEqual(out, b"75\n")

    def test_q11_jvm_prints_75(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q11" / "D.hs", FIXTURES / "Q11" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                for name, con in (("a", "A"), ("b", "B"), ("c", "A")):
                    rhs = con_rhs_of(docs, "D", name)
                    assert_con_shape(self, rhs, f"D.{name}", con, 2)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "75\n")


class PointerIdentity(unittest.TestCase):
    def test_q9_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q09" / "D.hs", FIXTURES / "Q09" / "E.hs",
                                     FIXTURES / "Q09" / "Main.hs"], level)
                self.assertEqual(out, b"1\n")

    def test_q9_jvm_prints_1(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q09" / "D.hs", FIXTURES / "Q09" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "xs")
                assert_con_shape(self, rhs, "D.xs", ":", 2)
                assert_self_loop(self, rhs, "D.xs", "xs", [1])
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "1\n")

    def test_q12_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q12" / "D.hs", FIXTURES / "Q12" / "E.hs",
                                     FIXTURES / "Q12" / "Main.hs"], level)
                self.assertEqual(out, b"3\n")

    def test_q12_jvm_prints_3(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q12" / "D.hs", FIXTURES / "Q12" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "xs")
                assert_con_shape(self, rhs, "D.xs", ":", 2)
                assert_self_loop(self, rhs, "D.xs", "xs", [1])
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "3\n")


class SharedStaticAcrossModules(unittest.TestCase):
    """XC-1 p1: one acyclic static reached from two modules is built once.

    E is planned first (e1 names D.d2), then D (d3 names d2 again). A
    per-call Tarjan walk rebuilds d2: e1's tail keeps the first Con while
    the slots hold the second, so the first identity bit reads 0.
    """

    def test_q13_native_differential(self) -> None:
        for level, want in (("-O0", b"1\n"), ("-O1", b"11\n")):
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q13" / "D.hs", FIXTURES / "Q13" / "E.hs",
                                     FIXTURES / "Q13" / "Main.hs"], level)
                self.assertEqual(out, want)

    def test_q13_jvm_prints_11(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q13" / "D.hs", FIXTURES / "Q13" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "d2")
                assert_con_shape(self, rhs, "D.d2", "C", 2)
                assert_static_tail(self, rhs, "D.d2", "N")
                rhs = con_rhs_of(docs, "D", "d3")
                assert_con_shape(self, rhs, "D.d3", "C", 2)
                assert_static_tail(self, rhs, "D.d3", "d2")
                rhs = con_rhs_of(docs, "E", "e1")
                assert_con_shape(self, rhs, "E.e1", "C", 2)
                assert_static_tail(self, rhs, "E.e1", "d2")
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "11\n")

    def test_q13_O0_signal_bit_agrees_with_native(self) -> None:
        """At -O0 native prints `1`: b2 is a pointer-tag artifact (D's d3
        stores the tagged d2_closure+1; E's reference is untagged), not a
        sharing signal. Only the b1 bit is oracle-fixed; the JVM (tag-free)
        must agree on it."""
        with tempfile.TemporaryDirectory() as tmp:
            c, jar, _ = compile_program(Path(tmp), [FIXTURES / "Q13" / "D.hs", FIXTURES / "Q13" / "E.hs"],
                                        "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            r = launch(jar, "E.entry", "5")
            self.assertEqual(r.returncode, 0, r.stderr)
            native = native_output([FIXTURES / "Q13" / "D.hs", FIXTURES / "Q13" / "E.hs",
                                    FIXTURES / "Q13" / "Main.hs"], "-O0")
            self.assertEqual(int(r.stdout) % 10, int(native) % 10)
            self.assertEqual(int(native) % 10, 1)


class SharedCycleAcrossModules(unittest.TestCase):
    """XC-1 p2: one cyclic static reached from two modules is built once.

    E is planned first (e1 names D.xs, a self-loop), then D (ys names xs
    again). A per-call Tarjan walk rebuilds the cycle with a second holder
    set: every cross view disagrees, so all three identity bits read 0.
    """

    def test_q14_native_differential(self) -> None:
        for level, want in (("-O0", b"10\n"), ("-O1", b"111\n")):
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q14" / "D.hs", FIXTURES / "Q14" / "E.hs",
                                     FIXTURES / "Q14" / "Main.hs"], level)
                self.assertEqual(out, want)

    def test_q14_jvm_prints_111(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q14" / "D.hs", FIXTURES / "Q14" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "xs")
                assert_con_shape(self, rhs, "D.xs", "C", 2)
                assert_self_loop(self, rhs, "D.xs", "xs", [1])
                rhs = con_rhs_of(docs, "D", "ys")
                assert_con_shape(self, rhs, "D.ys", "C", 2)
                assert_static_tail(self, rhs, "D.ys", "xs")
                rhs = con_rhs_of(docs, "E", "e1")
                assert_con_shape(self, rhs, "E.e1", "C", 2)
                assert_static_tail(self, rhs, "E.e1", "xs")
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "111\n")

    def test_q14_O0_signal_bit_agrees_with_native(self) -> None:
        """At -O0 native prints `10`: b1/b3 are ENTER-retag artifacts (the
        `case t of` re-tags the untagged cross-module field), not sharing
        signals. Only the b2 bit is oracle-fixed; the JVM must agree on it."""
        with tempfile.TemporaryDirectory() as tmp:
            c, jar, _ = compile_program(Path(tmp), [FIXTURES / "Q14" / "D.hs", FIXTURES / "Q14" / "E.hs"],
                                        "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            r = launch(jar, "E.entry", "5")
            self.assertEqual(r.returncode, 0, r.stderr)
            native = native_output([FIXTURES / "Q14" / "D.hs", FIXTURES / "Q14" / "E.hs",
                                    FIXTURES / "Q14" / "Main.hs"], "-O0")
            self.assertEqual((int(r.stdout) // 10) % 10, (int(native) // 10) % 10)
            self.assertEqual((int(native) // 10) % 10, 1)


class CasThroughHolder(unittest.TestCase):
    """XS-OD-4: every CAS primop sees through link holders.

    E passes t (tail xs: a link holder on the JVM) to D.doCas, which stores
    it and CASes with xs as the expected value. Native swaps (flag 0#) at
    both levels: the CAS runs in D, xs's home module, so the tag artifact
    behind the Q13/Q14 -O0 values does not apply. One differential per CAS
    primop: casMutVar# (Q15, the p3 case), casArray# (Q16),
    casSmallArray# (Q17). Fingerprint: flag * 100 + tag(cell after the
    CAS) → 9. The read-back (review p4/p5) pins the RTS half: M-A/M-B
    (raw VarHandle CAS) report flag 0 while the cell keeps t, printing 1.
    """

    CASES = ("Q15", "Q16", "Q17")

    def test_cas_native_differential(self) -> None:
        for fixture in self.CASES:
            for level in LEVELS:
                with self.subTest(fixture=fixture, level=level):
                    out = native_output([FIXTURES / fixture / "D.hs", FIXTURES / fixture / "E.hs",
                                         FIXTURES / fixture / "Main.hs"], level)
                    self.assertEqual(out, b"9\n")

    def test_cas_jvm_prints_9(self) -> None:
        for fixture in self.CASES:
            for level in LEVELS:
                with self.subTest(fixture=fixture, level=level), tempfile.TemporaryDirectory() as tmp:
                    c, jar, docs = compile_program(Path(tmp), [FIXTURES / fixture / "D.hs",
                                                              FIXTURES / fixture / "E.hs"], level)
                    self.assertEqual(c.returncode, 0, c.stderr)
                    rhs = con_rhs_of(docs, "D", "xs")
                    assert_con_shape(self, rhs, "D.xs", "C", 2)
                    assert_self_loop(self, rhs, "D.xs", "xs", [1])
                    rhs = con_rhs_of(docs, "D", "newC")
                    assert_con_shape(self, rhs, "D.newC", "C", 2)
                    assert_static_tail(self, rhs, "D.newC", "N")
                    r = launch(jar, "E.entry", "5")
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(r.stdout, "9\n")


def xsprobe(jar: Path, entry: str = "E.entry") -> subprocess.CompletedProcess:
    """Link the program without running any block; report the statics census."""
    root = build_root_guard.resolve_build_root(ROOT)
    rts, rts_test = root / "jvm" / "rts", root / "jvm" / "rts-test"
    if not rts.is_dir() or not rts_test.is_dir():
        raise AssertionError(f"missing JVM classes under {root}/jvm; run make jvm-fast first")
    return procgroup.run([java(), "-Xmx1g", "-cp", f"{rts}{os.pathsep}{rts_test}", "ghcjvm.rts.XsProbe",
                          str(jar), entry], capture_output=True, text=True, timeout=300)


class LinkProbe(unittest.TestCase):
    def probe_program(self, fixture: str, level: str) -> subprocess.CompletedProcess:
        with tempfile.TemporaryDirectory() as tmp:
            c, jar, _ = compile_program(Path(tmp), [FIXTURES / fixture / "D.hs", FIXTURES / fixture / "E.hs"],
                                        level)
            self.assertEqual(c.returncode, 0, c.stderr)
            return xsprobe(jar)

    def test_q1_probe_function_field_is_a_pap(self) -> None:
        """XS-2: the Box field holds Pap.ofFunction(info), never a raw Info."""
        for level in LEVELS:
            with self.subTest(level=level):
                r = self.probe_program("Q01", level)
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "registry-size 0\nslot D.box Con$R1\ncon D.Box Pap\n"
                                 "distinct-cons D.box 1\n")

    def test_q2_probe_caf_field_is_the_registry_cell(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                r = self.probe_program("Q02", level)
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout,
                                 "registry-size 1\n"
                                 "registry-key D.{\"entity\":\"binding\",\"module\":\"D\",\"name\":\"k\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}\n"
                                 "slot D.box Con$R1\ncon D.B Thunk\nthunk user state=0 payload=null\n"
                                 "distinct-cons D.box 1\n")

    def test_q6_probe_self_cycle_holder(self) -> None:
        """XR-6: the back-edge field holds a holder; after link it is
        INDIRECTION (state 2) with a Con payload, and it is not registered."""
        for level in LEVELS:
            with self.subTest(level=level):
                r = self.probe_program("Q06", level)
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout,
                                 "registry-size 0\nslot D.xs Con$R2\n"
                                 "con GHC.Internal.Types.: Con$W1 holder\ncon GHC.Internal.Types.I#\n"
                                 "holder state=2 payload=Con$R2\n"
                                 "distinct-cons D.xs 1\ndistinct-cons D.xs1#0 1\n")

    def test_q8_probe_two_cafs_no_holders(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                r = self.probe_program("Q08", level)
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout,
                                 "registry-size 2\n"
                                 "registry-key D.{\"entity\":\"binding\",\"module\":\"D\",\"name\":\"getK\",\"ns\":\"v\",\"unit\":\"main\"}\n"
                                 "registry-key D.{\"entity\":\"binding\",\"module\":\"D\",\"name\":\"k\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}\n"
                                 "slot D.k Thunk\nslot D.box Con$R1\nslot D.getK Thunk\n"
                                 "thunk user state=0 payload=null\ncon D.B Thunk\n"
                                 "thunk user state=0 payload=null\n"
                                 "distinct-cons D.box 1\n")

    def test_q11_probe_three_member_cycle(self) -> None:
        """XR-3: sorted build (a, b, c); exactly the fields naming
        not-yet-built members hold holders (a.tail, b.tail); c.tail is the
        built a constructor. Only b has a slot (a/c are read from fields)."""
        r = self.probe_program("Q11", "-O0")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout,
                         "registry-size 0\nslot D.b Con$R2\ncon D.B Con$W1 holder\n"
                         "con GHC.Internal.Types.I#\nholder state=2 payload=Con$R2\n"
                         "con D.A Con$W1 Con$R2\ncon GHC.Internal.Types.I#\n"
                         "con D.A Con$W1 holder\ncon GHC.Internal.Types.I#\n"
                         "holder state=2 payload=Con$R2\n"
                         "distinct-cons D.a 1\ndistinct-cons D.a1#0 1\n"
                         "distinct-cons D.b 1\ndistinct-cons D.b1#0 1\n"
                         "distinct-cons D.c 1\ndistinct-cons D.c1#0 1\n")

    def test_q11_probe_O1_floats_one_caf(self) -> None:
        """-O1 floats the `go 7# b` walk into the nullary CAF E.entry1; the
        holder placement is unchanged and the registry holds only that CAF."""
        r = self.probe_program("Q11", "-O1")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout,
                         "registry-size 1\n"
                         "registry-key E.{\"entity\":\"binding\",\"module\":\"E\",\"name\":\"entry1\",\"ns\":\"v\",\"unit\":\"main\"}\n"
                         "slot D.b Con$R2\nslot E.entry1 Thunk\ncon D.B Con$W1 holder\n"
                         "thunk user state=0 payload=null\ncon GHC.Internal.Types.I#\n"
                         "holder state=2 payload=Con$R2\ncon D.A Con$W1 Con$R2\n"
                         "con GHC.Internal.Types.I#\ncon D.A Con$W1 holder\n"
                         "con GHC.Internal.Types.I#\nholder state=2 payload=Con$R2\n"
                         "distinct-cons D.a 1\ndistinct-cons D.a1#0 1\n"
                         "distinct-cons D.b 1\ndistinct-cons D.b1#0 1\n"
                         "distinct-cons D.c 1\ndistinct-cons D.c1#0 1\n")

    def test_q13_probe_shared_static_built_once(self) -> None:
        """XC-1: D.d2 is reached from E (planned first) and from D; the
        census counts one Con per static key, never two."""
        for level, e1 in (("-O0", "E.e1#0"), ("-O1", "E.e1")):
            with self.subTest(level=level):
                r = self.probe_program("Q13", level)
                self.assertEqual(r.returncode, 0, r.stderr)
                if level == "-O1":
                    head = ("registry-size 2\n"
                            "registry-key D.{\"entity\":\"binding\",\"module\":\"D\",\"name\":\"lvl\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}\n"
                            "registry-key E.{\"entity\":\"binding\",\"module\":\"E\",\"name\":\"lvl\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}\n")
                    slots = ("slot D.d3 Con$W1R1\nslot D.lvl Thunk\nslot E.e1 Con$W1R1\n"
                             "slot E.lvl Thunk\nslot D.d2 Con$W1R1\n")
                    walk = ("con D.C Con$W1R1\nthunk user state=0 payload=null\n"
                            "con D.C Con$W1R1\nthunk user state=0 payload=null\n"
                            "con D.C Con$C0\ncon D.N\n")
                else:
                    head = "registry-size 0\n"
                    slots = "slot D.d3 Con$W1R1\nslot E.e1 Con$W1R1\nslot D.d2 Con$W1R1\n"
                    walk = "con D.C Con$W1R1\ncon D.C Con$W1R1\ncon D.C Con$C0\ncon D.N\n"
                tail = ("distinct-cons D.N 1\ndistinct-cons D.d2 1\n"
                        "distinct-cons D.d3 1\ndistinct-cons %s 1\n" % e1)
                self.assertEqual(r.stdout, head + slots + walk + tail)

    def test_q14_probe_shared_cycle_built_once(self) -> None:
        """XC-1: D.xs (a self-loop) is reached from E (planned first) and
        from D; one Con per static key, one holder set for the cycle."""
        for level, e1 in (("-O0", "E.e1#0"), ("-O1", "E.e1")):
            with self.subTest(level=level):
                r = self.probe_program("Q14", level)
                self.assertEqual(r.returncode, 0, r.stderr)
                if level == "-O1":
                    head = ("registry-size 2\n"
                            "registry-key D.{\"entity\":\"binding\",\"module\":\"D\",\"name\":\"lvl\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}\n"
                            "registry-key E.{\"entity\":\"binding\",\"module\":\"E\",\"name\":\"lvl\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}\n")
                    slots = ("slot D.ys Con$W1R1\nslot D.lvl Thunk\nslot E.e1 Con$W1R1\n"
                             "slot E.lvl Thunk\nslot D.xs Con$W1R1\n")
                    walk = ("con D.C Con$W1R1\nthunk user state=0 payload=null\n"
                            "con D.C Con$W1R1\nthunk user state=0 payload=null\n"
                            "con D.C holder\nholder state=2 payload=Con$W1R1\n")
                else:
                    head = "registry-size 0\n"
                    slots = "slot D.ys Con$W1R1\nslot E.e1 Con$W1R1\nslot D.xs Con$W1R1\n"
                    walk = "con D.C Con$W1R1\ncon D.C Con$W1R1\ncon D.C holder\nholder state=2 payload=Con$W1R1\n"
                tail = ("distinct-cons D.xs 1\ndistinct-cons D.ys 1\n"
                        "distinct-cons %s 1\n" % e1)
                self.assertEqual(r.stdout, head + slots + walk + tail)

    def test_probe_is_deterministic_across_runs(self) -> None:
        """Holder placement is identical across runs (fresh JVM each)."""
        for fixture, level in (("Q06", "-O0"), ("Q06", "-O1"), ("Q11", "-O0"), ("Q11", "-O1")):
            with self.subTest(fixture=fixture, level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, _ = compile_program(Path(tmp), [FIXTURES / fixture / "D.hs",
                                                        FIXTURES / fixture / "E.hs"], level)
                self.assertEqual(c.returncode, 0, c.stderr)
                first, second = xsprobe(jar), xsprobe(jar)
                self.assertEqual(first.returncode, 0, first.stderr)
                self.assertEqual(second.returncode, 0, second.stderr)
                self.assertEqual(first.stdout, second.stdout)

    def test_probe_mirrors_link_refusal(self) -> None:
        """Exit status mirrors the launcher: a tampered manifest refuses with 3."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            c, jar, _ = compile_program(work, [FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs"], "-O0")
            self.assertEqual(c.returncode, 0, c.stderr)
            addr_id = named(read_manifest(jar, "hs/main/D.link.json")["bindings"], "$trModule1")["id"]

            def edit(m: dict) -> None:
                box = named(m["static_defs"], "box")
                box["args"][0] = {"static": addr_id, "kind": "binding"}
                named(m["bindings"], "box")["refs"].append(addr_id)

            bad = edited_jar(jar, work / "tampered.jar", "hs/main/D.link.json", edit)
            r = xsprobe(bad)
            self.assertEqual(r.returncode, 3, r.stderr)
            self.assertIn("link refused: static D.box names D.$trModule1", r.stderr)
            self.assertEqual(r.stdout, "")


if __name__ == "__main__":
    unittest.main()
