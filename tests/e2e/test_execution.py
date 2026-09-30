# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 AC5-AC10: the skeleton corpus through the whole path.

Every program is built by `scripts/ghc_jvm.py build`: frontend, validator,
compiler and link check. The driver has no way to skip the validator.

- AC5  every positive program at -O0 and -O1 prints its frozen native output.
- AC6  S04Deep and S05Mutual at depth 1,000,000 pass under -Xss256k and under
       -Xint; no run raises StackOverflowError; recursion past an explicit
       small stack limit ends in the typed stack-limit fault (N6).
- AC7  S06Tuple's block methods allocate nothing; S07Data's do (control).
- AC8  N03-N04 are refused at link, naming the binding and the reason, and no
       JAR remains; N01Thunk and N02Unknown are admitted under Goal 0006
       (freeze §14 Revisions 3–4); N05Cycle is admitted under XS-OD-2
       (intra-module constructor cycles link; byte-identical archive under
       oracle/0000/evidence/2026-09-30-xstatics-n05cycle-retired/, positive
       pinned by N05CycleAdmitted against tool-captured expected outputs,
       freeze §14 Revision 9); S10Unused links and runs (AC5). The
       standing negative total stays at three, pinned by
       StandingNegativeTotal: N03Foreign, N04Base, and the genuine
       cross-module constructor-cycle refusal (Q18,
       test_xstatics.GenuineCrossModuleCycle). Tamper-constructed
       refusals run uncounted.
- AC9  the generated classes run under -Xverify:all; a missing identity and an
       arity mismatch in a tampered manifest are refused before any block runs.
- AC10 no generated method writes a static field, or a field of a generated
       class outside a constructor (with a planted control); S03Loop yields at
       least once per fuel interval; S04Deep and S06Tuple pass under the
       live-extent check.

Builds are cached per program and level in one temporary directory for the run.
"""
from __future__ import annotations

import io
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
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
CORPUS = ROOT / "oracle" / "0022" / "corpus"
EXPECTED = ROOT / "oracle" / "0022" / "expected"
LEVELS = ("-O0", "-O1")
POSITIVE = sorted(p.name for p in CORPUS.iterdir() if p.is_dir() and p.name.startswith("S"))
TIMEOUT = 900
_WORK = tempfile.TemporaryDirectory()
_BUILDS: dict[tuple[str, str], tuple[subprocess.CompletedProcess, Path]] = {}


def modules(program: str) -> list[Path]:
    return sorted(p for p in (CORPUS / program).glob("*.hs") if p.name != "Main.hs")


def build(program: str, level: str) -> tuple[subprocess.CompletedProcess, Path]:
    key = (program, level)
    if key not in _BUILDS:
        out = Path(_WORK.name) / f"{program}{level}"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{program}.entry",
                            level, *map(str, modules(program))], capture_output=True, text=True, timeout=TIMEOUT)
        _BUILDS[key] = (r, out)
    return _BUILDS[key]


def jar_of(program: str, level: str, test: unittest.TestCase) -> Path:
    r, out = build(program, level)
    test.assertEqual(r.returncode, 0, f"{program} {level} build failed:\n{r.stderr}")
    return out / "program.jar"


def run(jar: Path, program: str, n: str, *options: str) -> subprocess.CompletedProcess:
    """Launch a program with the goal's resource budget: -Xmx1g and a timeout."""
    return procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", *options, str(jar), f"{program}.entry", n],
                          capture_output=True, text=True, timeout=TIMEOUT)


def args_of(program: str) -> str:
    return (CORPUS / program / "ARGS").read_text(encoding="utf-8").strip()


def javap(jar: Path, class_name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    tool = str(Path(home) / "bin" / "javap") if home else "javap"
    r = procgroup.run([tool, "-c", "-p", "-classpath", str(jar), class_name], capture_output=True, text=True, timeout=300)
    if r.returncode != 0:
        raise AssertionError(r.stderr)
    return r.stdout


def methods(listing: str) -> dict[str, list[str]]:
    """Method name -> instruction lines, from `javap -c -p`.

    javap prints a constructor under its qualified class name; it is keyed
    as `<init>`.
    """
    out: dict[str, list[str]] = {}
    current = None
    for line in listing.splitlines():
        m = re.match(r"^  (?:[\w<>\[\]$.]+ )*([\w<>$.]+)\(.*\);$", line)
        if m:
            current = "<init>" if "." in m.group(1) else m.group(1)
            out[current] = []
        elif current and re.match(r"^\s+\d+: ", line):
            out[current].append(line.strip())
    return out


def allocations(listing: str) -> list[str]:
    return [f"{name}: {ins}" for name, body in methods(listing).items() if re.fullmatch(r"b\d+", name)
            for ins in body if re.search(r"\b(new|newarray|anewarray|multianewarray)\b", ins)]


def hidden_state(listing: str) -> list[str]:
    bad = []
    for name, body in methods(listing).items():
        for ins in body:
            if "putstatic" in ins:
                bad.append(f"{name}: {ins}")
            if name != "<init>" and re.search(r"putfield\s+#\d+\s+// Field (?!ghcjvm/rts/)", ins):
                bad.append(f"{name}: {ins}")
    return bad


def module_classes(jar: Path) -> list[str]:
    with zipfile.ZipFile(jar) as z:
        return sorted(n[:-len(".class")].replace("/", ".") for n in z.namelist() if n.endswith(".class"))


class Execution(unittest.TestCase):
    def test_every_positive_program_matches_its_native_output(self) -> None:
        self.assertEqual(len(POSITIVE), 10)
        for program in POSITIVE:
            for level in LEVELS:
                with self.subTest(program=program, level=level):
                    jar = jar_of(program, level, self)
                    r = run(jar, program, args_of(program))
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(r.stdout.encode(), (EXPECTED / f"{program}{level}.out").read_bytes())

    def test_a_wrong_output_would_be_seen(self) -> None:
        """Control: the comparison distinguishes programs."""
        self.assertNotEqual((EXPECTED / "S01Lit-O0.out").read_bytes(), (EXPECTED / "S04Deep-O0.out").read_bytes())


class JavaStackIndependence(unittest.TestCase):
    def test_deep_recursion_needs_no_java_stack(self) -> None:
        for program in ("S04Deep", "S05Mutual"):
            for level in LEVELS:
                jar = jar_of(program, level, self)
                for jvm in (["--jvm", "-Xss256k"], ["--jvm", "-Xint", "--jvm", "-Xss256k"]):
                    with self.subTest(program=program, level=level, jvm=jvm):
                        r = run(jar, program, "1000000", *jvm)
                        self.assertEqual(r.returncode, 0, r.stderr)
                        self.assertNotIn("StackOverflowError", r.stderr)
                        self.assertEqual(r.stdout.encode(), (EXPECTED / f"{program}{level}.out").read_bytes())

    def test_recursion_past_the_stack_limit_is_a_typed_fault(self) -> None:
        jar = jar_of("S04Deep", "-O1", self)
        r = run(jar, "S04Deep", "1000000", "--stack-limit", "1000")
        self.assertEqual(r.returncode, 4, r.stderr)
        self.assertIn("stack limit exceeded", r.stderr)
        self.assertNotIn("StackOverflowError", r.stderr)


class NoAbiTuple(unittest.TestCase):
    def test_unboxed_tuple_paths_allocate_nothing(self) -> None:
        for level in LEVELS:
            jar = jar_of("S06Tuple", level, self)
            with self.subTest(level=level):
                listing = javap(jar, "hs.main.S06Tuple")
                self.assertTrue(any(re.fullmatch(r"b\d+", name) for name in methods(listing)), "no block methods scanned")
                self.assertEqual(allocations(listing), [])

    def test_the_allocation_scan_sees_constructor_allocation(self) -> None:
        """Control: S07Data allocates constructors in its block methods."""
        jar = jar_of("S07Data", "-O1", self)
        self.assertTrue(any("ghcjvm/rts/Con" in a for a in allocations(javap(jar, "hs.main.S07Data"))))


# Retired negative N05Cycle (standing-negatives rule, XF-1; freeze §14
# Revision 9). Was refused at link with "cyclic top-level constructors"
# naming "N05Cycle.ring" (-O0/-O1): ring = Ring 1# ring is a single-module
# self-loop, exactly the class operator order XS-OD-2 admits (an ordered
# flip, not a weakening). Byte-identical archive (program, OPT, harness,
# capture record):
# oracle/0000/evidence/2026-09-30-xstatics-n05cycle-retired/. Admitted as
# a positive by N05CycleAdmitted below against tool-captured expected
# outputs. Replacement counted negative: the genuine Q18 cross-module
# constructor-cycle refusal (test_xstatics.GenuineCrossModuleCycle).
REFUSALS = {
    "N03Foreign": ("N03Foreign.entry", "foreign operation labs"),
    "N04Base": ("N04Base.entry", "not in the program"),
}


class Refusals(unittest.TestCase):
    def test_negative_programs_are_refused_at_link_and_leave_no_jar(self) -> None:
        self.assertEqual(len(REFUSALS), 2)
        for program, (binding, reason) in REFUSALS.items():
            for level in (CORPUS / program / "OPT").read_text(encoding="utf-8").split():
                with self.subTest(program=program, level=level):
                    r, out = build(program, level)
                    self.assertEqual(r.returncode, 5, r.stderr)
                    self.assertIn("link refused", r.stderr)
                    self.assertIn(binding, r.stderr)
                    self.assertIn(reason, r.stderr)
                    self.assertFalse((out / "program.jar").exists())
                    self.assertFalse((out / "program.jar.building").exists())


class N05CycleAdmitted(unittest.TestCase):
    def test_admitted_cycle_links_and_matches_native(self) -> None:
        """N05Cycle (ring = Ring 1# ring) links under XS-OD-2 and matches native.

        Expected outputs are tool-captured (pinned oracle,
        scripts/goal0022_expected.py's native_output at -O0/-O1, harness
        in the S01Lit shape, ARGS 5) into
        oracle/0022/expected/N05Cycle-O0.out / -O1.out; the capture record
        is oracle/0000/evidence/2026-09-30-xstatics-n05cycle-retired/.
        The corpus program and OPT levels are frozen and untouched.
        """
        for level in (CORPUS / "N05Cycle" / "OPT").read_text(encoding="utf-8").split():
            with self.subTest(level=level):
                jar = jar_of("N05Cycle", level, self)
                r = run(jar, "N05Cycle", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout.encode(), (EXPECTED / f"N05Cycle{level}.out").read_bytes())


class StandingNegativeTotal(unittest.TestCase):
    """The counted 0022 negative total stands at three, enforced by one check.

    N03Foreign and N04Base refuse as genuine corpus programs (Refusals);
    the cyclic-constructor category holds one counted genuine refusal,
    the Q18 hs-boot cross-module cycle
    (test_xstatics.GenuineCrossModuleCycle, run here to bind the total).
    Tamper-constructed refusals (VerificationAndLinking here,
    TamperNegatives there) run but are not counted.
    """

    def test_two_refusals_plus_the_genuine_cycle_is_three(self) -> None:
        self.assertEqual(len(REFUSALS), 2)
        r = procgroup.run(
            [sys.executable, "-m", "unittest", "-v", "tests.e2e.test_xstatics.GenuineCrossModuleCycle"],
            cwd=ROOT, capture_output=True, text=True, timeout=600)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(len(REFUSALS) + 1, 3)


class VerificationAndLinking(unittest.TestCase):
    def test_generated_classes_run_under_xverify_all(self) -> None:
        for program in POSITIVE:
            jar = jar_of(program, "-O1", self)
            with self.subTest(program=program):
                r = run(jar, program, args_of(program), "--jvm", "-Xverify:all")
                self.assertEqual(r.returncode, 0, r.stderr)

    def _tampered(self, edit) -> subprocess.CompletedProcess:
        jar = jar_of("S08Xmod", "-O1", self)
        entries = {}
        with zipfile.ZipFile(jar) as z:
            for name in z.namelist():
                entries[name] = z.read(name)
        name = "hs/main/S08Lib.link.json"
        manifest = json.loads(entries[name])
        edit(manifest)
        entries[name] = json.dumps(manifest, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode()
        target = Path(_WORK.name) / f"tampered-{len(os.listdir(_WORK.name))}.jar"
        with zipfile.ZipFile(target, "w") as z:
            for n in sorted(entries):
                z.writestr(n, entries[n])
        return run(target, "S08Xmod", args_of("S08Xmod"))

    @staticmethod
    def _scale(manifest):
        return [b for b in manifest["bindings"] if b["id"]["name"] in ("scale", "$wscale") and b["kind"] == "function"]

    def test_a_missing_identity_is_refused_before_running(self) -> None:
        def drop(manifest):
            for b in self._scale(manifest):
                manifest["bindings"].remove(b)
        r = self._tampered(drop)
        self.assertEqual(r.returncode, 3, r.stderr)
        self.assertIn("missing identity", r.stderr)
        self.assertEqual(r.stdout, "")

    def test_an_arity_mismatch_is_refused_before_running(self) -> None:
        def widen(manifest):
            for b in self._scale(manifest):
                b["arity"] += 1
        r = self._tampered(widen)
        self.assertEqual(r.returncode, 3, r.stderr)
        self.assertIn("arity", r.stderr)
        self.assertEqual(r.stdout, "")

    def test_a_representation_mismatch_is_refused_before_running(self) -> None:
        def retype(manifest):
            for b in self._scale(manifest):
                b["arg_reps"][0] = "word" if b["arg_reps"][0] != "word" else "int"
        r = self._tampered(retype)
        self.assertEqual(r.returncode, 3, r.stderr)
        self.assertIn("representations", r.stderr)
        self.assertEqual(r.stdout, "")

    def test_an_untampered_copy_links(self) -> None:
        """Control: rewriting the JAR without an edit still runs."""
        r = self._tampered(lambda manifest: None)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout.encode(), (EXPECTED / "S08Xmod-O1.out").read_bytes())


class NoHiddenStateAndPolls(unittest.TestCase):
    def test_generated_classes_hold_no_mutable_state(self) -> None:
        for program in POSITIVE:
            for level in LEVELS:
                jar = jar_of(program, level, self)
                for cls in module_classes(jar):
                    with self.subTest(program=program, level=level, cls=cls):
                        self.assertEqual(hidden_state(javap(jar, cls)), [])

    def test_the_state_scan_sees_a_planted_write(self) -> None:
        """Control: a static write, and a generated-class field write outside a constructor.

        The same field write inside the constructor, and a write to the fiber,
        are not reported.
        """
        planted = ("  public hs.main.X(ghcjvm.rts.Info[], java.lang.Object[], ghcjvm.rts.Info[]);\n    Code:\n"
                   "       0: putfield      #9                  // Field hs/main/X.cache:Ljava/lang/Object;\n"
                   "  public int b3(ghcjvm.rts.Fiber);\n    Code:\n"
                   "       0: putstatic     #7                  // Field hs/main/X.count:I\n"
                   "       3: putfield      #9                  // Field hs/main/X.cache:Ljava/lang/Object;\n"
                   "       6: putfield      #11                 // Field ghcjvm/rts/Fiber.next:Lghcjvm/rts/Info;\n")
        found = hidden_state(planted)
        self.assertEqual(found, ["b3: 0: putstatic     #7                  // Field hs/main/X.count:I",
                                 "b3: 3: putfield      #9                  // Field hs/main/X.cache:Ljava/lang/Object;"])

    def test_a_non_allocating_loop_yields_per_fuel_interval(self) -> None:
        jar = jar_of("S03Loop", "-O1", self)
        iterations = int(args_of("S03Loop"))
        for fuel in (65536, 1000):
            with self.subTest(fuel=fuel):
                r = run(jar, "S03Loop", str(iterations), "--stats", "--fuel", str(fuel))
                self.assertEqual(r.returncode, 0, r.stderr)
                yields = int(re.search(r"yields=(\d+)", r.stderr).group(1))
                self.assertGreaterEqual(yields, iterations // fuel)

    def test_live_extent_holds_at_every_safe_point(self) -> None:
        for program in ("S04Deep", "S06Tuple", "S07Data", "S08Xmod"):
            for level in LEVELS:
                jar = jar_of(program, level, self)
                with self.subTest(program=program, level=level):
                    r = run(jar, program, args_of(program), "--check-live-extent")
                    self.assertEqual(r.returncode, 0, r.stderr)


class ReproducibleJar(unittest.TestCase):
    def test_two_builds_give_byte_identical_jars(self) -> None:
        first = jar_of("S08Xmod", "-O1", self).read_bytes()
        out = Path(_WORK.name) / "S08Xmod-again"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", "S08Xmod.entry", "-O1",
                            *map(str, modules("S08Xmod"))], capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual((out / "program.jar").read_bytes(), first)


AC13 = ROOT / "tests" / "e2e" / "fixtures" / "ac13"


class EntryContract(unittest.TestCase):
    """AC13 review F1: the launcher printed whatever an entry left in the first
    word register, so an entry returning a boxed Int or a Double# ran with exit
    0. Its result representation must be Int#, checked at link."""

    def test_an_entry_with_another_result_representation_is_refused_at_link(self) -> None:
        for name, rep in (("E1Boxed", "lifted"), ("E1Double", "double")):
            with self.subTest(fixture=name), tempfile.TemporaryDirectory() as tmp:
                out = Path(tmp) / name
                r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{name}.entry", "-O1",
                                   str(AC13 / name / f"{name}.hs")], timeout=TIMEOUT)
                self.assertEqual(r.returncode, 5, r.stderr)
                self.assertIn("link refused", r.stderr)
                self.assertIn(f"must return [int], it returns [{rep}]", r.stderr)
                self.assertFalse((out / "program.jar").exists())


class DeepNesting(unittest.TestCase):
    """AC13 review F5: a deeply nested source passed the frontend and the
    validator, and the compiler died with StackOverflowError (exit 1). It must
    refuse the document with a diagnostic."""

    def test_a_too_deep_document_is_refused_not_crashed(self) -> None:
        depth = 4000
        # Explicit braces, so layout does not constrain the nesting.
        body = "".join(f"case x{i} +# 1# of {{ x{i + 1} -> " for i in range(depth)) + f"x{depth}" + " }" * depth
        source = ("{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\nmodule DeepSrc (entry) where\nimport GHC.Exts\n"
                  "entry :: Int# -> Int#\nentry x0 = " + body + "\n")
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "DeepSrc.hs"
            src.write_text(source)
            out = Path(tmp) / "out"
            r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", "DeepSrc.entry", "-O0",
                               str(src)], timeout=TIMEOUT)
            self.assertEqual(r.returncode, 4, r.stderr[-2000:])
            self.assertIn("nests too deeply", r.stderr)
            self.assertNotIn("StackOverflowError", r.stderr)
            self.assertFalse((out / "program.jar").exists())


class DriverDiagnostics(unittest.TestCase):
    """Review of c6d5c74d, A5 and driver plumbing: a usage error is typed, and a
    validator refusal is reported, maps to exit 3 and leaves no JAR."""

    def test_a_trailing_jvm_flag_is_a_usage_error(self) -> None:
        r = procgroup.run([sys.executable, str(DRIVER), "run", "--jvm"], capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 2, r.stderr)
        self.assertIn("--jvm needs a JVM option", r.stderr)
        self.assertNotIn("Traceback", r.stderr)

    def test_a_validator_refusal_is_reported_and_leaves_no_jar(self) -> None:
        """A stub validator that refuses every document stands in for a real refusal;
        the real validator's rules are tested in jstg2/.

        The driver runs `python3 -m jstg2` from its repository root, so the stub
        sits in a copy of that root: the driver script, a `jstg2/` stub, and a
        link to the real `.build/` tools. The environment is left unchanged.
        """
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "root"
            (root / "scripts").mkdir(parents=True)
            shutil.copy(DRIVER, root / "scripts" / DRIVER.name)
            shutil.copy(ROOT / "scripts" / "procgroup.py", root / "scripts" / "procgroup.py")
            shutil.copy(ROOT / "scripts" / "build_root_guard.py", root / "scripts" / "build_root_guard.py")
            subprocess.run(["git", "init", "-q", str(root)], check=True)
            (root / ".build").symlink_to(ROOT / ".build")
            stub = root / "jstg2"
            stub.mkdir()
            (stub / "__init__.py").write_text("")
            (stub / "__main__.py").write_text(
                "import sys\nfor d in sys.argv[1:]:\n    print(d + ': V9.9: #: planted refusal')\nsys.exit(3)\n")
            out = Path(tmp) / "out"
            r = procgroup.run([sys.executable, str(root / "scripts" / DRIVER.name), "build", "--out", str(out),
                                "--entry", "S01Lit.entry", "-O0", *map(str, modules("S01Lit"))],
                               capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(r.returncode, 3, r.stderr)
            self.assertIn("V9.9: #: planted refusal", r.stderr)
            self.assertFalse((out / "program.jar").exists())
            self.assertFalse((out / "program.jar.building").exists())

    @staticmethod
    def _stub_root(tmp: Path, compiler: str) -> tuple[Path, dict]:
        """A copy of the repository root whose tools are stubs.

        The frontend writes one document, the validator accepts it, and `java`
        (reached through JAVA_HOME) runs `compiler`, a shell fragment that sees
        the `--jar` path as `$jar`. The stub `java` writes its process id to
        `java.pid` next to the root.
        """
        root = tmp / "root"
        (root / "scripts").mkdir(parents=True)
        shutil.copy(DRIVER, root / "scripts" / DRIVER.name)
        shutil.copy(ROOT / "scripts" / "procgroup.py", root / "scripts" / "procgroup.py")
        shutil.copy(ROOT / "scripts" / "build_root_guard.py", root / "scripts" / "build_root_guard.py")
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        (root / "jstg2").mkdir()
        (root / "jstg2" / "__init__.py").write_text("")
        (root / "jstg2" / "__main__.py").write_text("import sys\nsys.exit(0)\n")
        (root / ".build" / "jvm").mkdir(parents=True)
        for jar in ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar"):
            (root / ".build" / "jvm" / jar).write_bytes(b"")
        frontend = root / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        frontend.parent.mkdir(parents=True)
        frontend.write_text('#!/bin/sh\nwhile [ $# -gt 0 ]; do\n  if [ "$1" = --jstg-out ]; then '
                            'mkdir -p "$2" && echo {} > "$2/M.jstg.json"; fi\n  shift\ndone\n')
        java = tmp / "jdk" / "bin" / "java"
        java.parent.mkdir(parents=True)
        java.write_text(f'#!/bin/sh\necho $$ > "{tmp}/java.pid"\njar=\n'
                        'while [ $# -gt 0 ]; do\n  if [ "$1" = --jar ]; then jar="$2"; fi\n  shift\ndone\n'
                        f"{compiler}\n")
        for tool in (frontend, java):
            tool.chmod(0o755)
        (tmp / "M.hs").write_text("module M where\n")
        return root, dict(os.environ, JAVA_HOME=str(tmp / "jdk"))

    def _stub_build(self, tmp: Path, compiler: str, *extra: str) -> tuple[subprocess.CompletedProcess, Path]:
        root, env = self._stub_root(tmp, compiler)
        out = tmp / "out"
        r = procgroup.run([sys.executable, str(root / "scripts" / DRIVER.name), "build", "--out", str(out),
                           "--entry", "M.entry", "-O0", *extra, str(tmp / "M.hs")],
                          env=env, capture_output=True, text=True, timeout=TIMEOUT)
        return r, out

    def assertNoPartialJar(self, out: Path) -> None:
        for name in ("program.jar", "program.jar.building", "program.jar.building.tmp"):
            self.assertFalse((out / name).exists(), name)
        self.assertLessEqual({p.name for p in out.iterdir()}, {"src", "jstg", "ghc"})

    def test_a_slow_step_ends_in_the_timeout_phase_with_no_partial_jar(self) -> None:
        """Freeze §11 and §7.3: a planted slow compiler, which has already written
        its partial JARs, is killed at the step limit; the build exits 6, names
        the step, leaves no partial JAR, and leaves no stub process running."""
        with tempfile.TemporaryDirectory() as tmp:
            r, out = self._stub_build(Path(tmp), ': > "$jar"; : > "$jar.tmp"; sleep 120', "--timeout", "3")
            self.assertEqual(r.returncode, 6, r.stderr)
            self.assertIn("ghc_jvm: compiler timed out after 3 s", r.stderr)
            self.assertNotIn("Traceback", r.stderr)
            self.assertNoPartialJar(out)
            pid = int((Path(tmp) / "java.pid").read_text())
            with self.assertRaises(ProcessLookupError):
                os.kill(pid, 0)

    def test_a_failing_step_keeps_its_phase_and_leaves_no_partial_jar(self) -> None:
        """Control: the same stub compiler failing at once exits 4, not 6, and its
        partial JARs are removed too."""
        with tempfile.TemporaryDirectory() as tmp:
            r, out = self._stub_build(Path(tmp), ': > "$jar"; : > "$jar.tmp"; exit 1', "--timeout", "60")
            self.assertEqual(r.returncode, 4, r.stderr)
            self.assertNotIn("timed out", r.stderr)
            self.assertNoPartialJar(out)


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
