# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 AC1 and AC2: the frontend's build, and the transparency of its hook.

AC1. `make frontend` builds `ghc-jvm-frontend` against the oracle store path
bound in `artifacts/native-ghc/manifest.json`, and no other GHC.

AC2. For every module of the Goal 0002 corpus (C1-C6) and of the frozen Goal
0022 corpus, with the hook installed and chained to codegen, `.hi` and `.o` are
byte-identical to the same driver without the hook, in the same output
directory. With `-dsuppress-uniques`, the frontend's `-ddump-stg-final` equals
the oracle `ghc` binary's, except the timestamp line. Byte comparison of `.hi`
is valid only within one output directory: its flags fingerprint depends on
the output path (oracle/0022/evidence/2026-09-14-stg-hook-probe/).

These tests fail, never skip, when the frontend or the oracle is missing: a
check that quietly does nothing is worse than none. Run them through
`make e2e`, which builds the frontend first, inside `nix develop`, which puts
the C toolchain the oracle's settings name on PATH.
"""
from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"

#: The frozen Goal 0002 and Goal 0022 corpora: protected inputs, read and
#: copied, never written. C7Reject needs ghc-heap and is not a
#: codegen-transparency case. A Goal 0022 program's native harness Main.hs is
#: not a program module.
CORPUS = ROOT / "oracle" / "0002" / "corpus"
CORPUS_0022 = ROOT / "oracle" / "0022" / "corpus"
SOURCES = [CORPUS / f"{m}.hs" for m in ["C1Prim", "C2Data", "C3Clos", "C4Rec", "C5Unar", "C6Xmod"]] + sorted(
    p for p in CORPUS_0022.glob("*/*.hs") if p.name != "Main.hs")
MODULES = [p.stem for p in SOURCES]
LEVELS = ["-O0", "-O1"]

TIMESTAMP = re.compile(r"^\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}\.\d+ UTC$")
TIMEOUT = 600


def oracle() -> Path:
    return Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"])


def run(argv: list[str], cwd: Path) -> subprocess.CompletedProcess:
    return procgroup.run(argv, cwd=cwd, capture_output=True, text=True, timeout=TIMEOUT)


def copy_modules(dst: Path) -> list[str]:
    dst.mkdir(parents=True, exist_ok=True)
    for p in SOURCES:
        shutil.copy(p, dst / p.name)
    return [p.name for p in SOURCES]


def products(outdir: Path) -> dict[str, bytes]:
    return {p.name: p.read_bytes() for p in sorted(outdir.iterdir()) if p.suffix in (".hi", ".o")}


def stg_dump(path: Path) -> list[str]:
    return [line for line in path.read_text(encoding="utf-8").splitlines() if not TIMESTAMP.match(line)]


class FrontendBuild(unittest.TestCase):
    def test_frontend_and_oracle_exist(self) -> None:
        self.assertTrue(FRONTEND.is_file(), f"{FRONTEND} is missing; run `make frontend`")
        self.assertTrue((oracle() / "bin" / "ghc").is_file(), f"oracle {oracle()} is not realized")

    def test_frontend_adds_no_ghc_beyond_the_bound_oracle(self) -> None:
        """The frontend references the bound oracle directly and no other GHC.

        Its closure may hold only the GHC-like paths the oracle's own closure
        already holds: the Goal 0020 oracle references its bootstrap compiler
        (ghc-9.8.4), which this goal inherits and does not build.
        """
        out = str(FRONTEND.parent.parent.resolve())
        ghc_like = re.compile(r"-ghc(-jvm-native-oracle)?-[0-9]")
        self.assertRegex(str(oracle()), ghc_like)  # control for the matcher
        direct = run(["nix-store", "-q", "--references", out], ROOT)
        self.assertEqual(direct.returncode, 0, direct.stderr)
        self.assertIn(str(oracle()), direct.stdout.split(), "the frontend does not reference the bound oracle")
        direct_other = [p for p in direct.stdout.split() if ghc_like.search(p) and p != str(oracle())]
        self.assertEqual(direct_other, [], f"the frontend references another GHC directly: {direct_other}")
        closure = run(["nix-store", "-qR", out], ROOT)
        oracle_closure = run(["nix-store", "-qR", str(oracle())], ROOT)
        self.assertEqual(closure.returncode, 0, closure.stderr)
        self.assertEqual(oracle_closure.returncode, 0, oracle_closure.stderr)
        inherited = set(oracle_closure.stdout.split())
        added = [p for p in closure.stdout.split() if ghc_like.search(p) and p not in inherited]
        self.assertEqual(added, [], f"the frontend's closure adds a GHC the oracle does not hold: {added}")

    def test_frontend_derivation_builds_no_ghc(self) -> None:
        """No derivation in the frontend derivation's whole closure builds a GHC.

        The oracle enters through `builtins.storePath`, as a source path, so its
        own derivation is not in this closure. The frontend's derivation is,
        and its name matches the pattern, so it alone is excluded.
        """
        out = FRONTEND.parent.parent.resolve()
        deriver = run(["nix-store", "-q", "--deriver", str(out)], ROOT)
        self.assertEqual(deriver.returncode, 0, deriver.stderr)
        drv = deriver.stdout.strip()
        closure = run(["nix-store", "-qR", drv], ROOT)
        self.assertEqual(closure.returncode, 0, closure.stderr)
        pattern = re.compile(r"-ghc[-.].*\.drv$")
        self.assertRegex(drv, pattern)  # control for the matcher
        ghc_drvs = [p for p in closure.stdout.split() if pattern.search(p) and p != drv]
        self.assertEqual(ghc_drvs, [], f"the frontend derivation's closure holds a GHC derivation: {ghc_drvs}")


class HookTransparency(unittest.TestCase):
    def test_hooked_and_unhooked_products_are_byte_identical_in_one_directory(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                t = Path(tmp)
                srcs = copy_modules(t / "src")
                same = t / "same"
                hooked = run([str(FRONTEND), "--jstg-out", str(t / "jstg"), level, "-no-link",
                              "-outputdir", str(same), *srcs], t / "src")
                self.assertEqual(hooked.returncode, 0, hooked.stderr)
                with_hook = products(same)
                shutil.rmtree(same)
                plain = run([str(FRONTEND), "--jstg-no-hook", level, "-no-link",
                             "-outputdir", str(same), *srcs], t / "src")
                self.assertEqual(plain.returncode, 0, plain.stderr)
                without_hook = products(same)
                self.assertEqual(len(with_hook), 2 * len(MODULES), sorted(with_hook))
                self.assertEqual(sorted(with_hook), sorted(without_hook))
                differing = [n for n in with_hook if with_hook[n] != without_hook[n]]
                self.assertEqual(differing, [], f"{level}: hook changed {differing}")

    def test_the_product_comparison_can_fail(self) -> None:
        """Control: -O0 and -O1 products of C4Rec differ, and the comparison sees it."""
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            srcs = copy_modules(t / "src")
            results = {}
            for level in LEVELS:
                same = t / "same"
                r = run([str(FRONTEND), "--jstg-no-hook", level, "-no-link", "-outputdir", str(same), *srcs], t / "src")
                self.assertEqual(r.returncode, 0, r.stderr)
                results[level] = products(same)["C4Rec.o"]
                shutil.rmtree(same)
            self.assertNotEqual(results["-O0"], results["-O1"])

    def test_frontend_stg_equals_the_oracle_binary_except_the_timestamp(self) -> None:
        ghc = oracle() / "bin" / "ghc"
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                t = Path(tmp)
                srcs = copy_modules(t / "src")
                flags = [level, "-no-link", "-ddump-stg-final", "-ddump-to-file", "-dsuppress-uniques"]
                fe = run([str(FRONTEND), "--jstg-out", str(t / "jstg"), *flags, "-outputdir", str(t / "fe"), *srcs], t / "src")
                self.assertEqual(fe.returncode, 0, fe.stderr)
                gh = run([str(ghc), "--make", *flags, "-outputdir", str(t / "gh"), *srcs], t / "src")
                self.assertEqual(gh.returncode, 0, gh.stderr)
                for m in MODULES:
                    a = stg_dump(t / "fe" / f"{m}.dump-stg-final")
                    b = stg_dump(t / "gh" / f"{m}.dump-stg-final")
                    self.assertTrue(any("Final STG" in line for line in a), f"{m}: not an STG dump")
                    self.assertEqual(a, b, f"{level} {m}: frontend STG differs from the oracle binary's")

    def test_unique_allocation_flags_act_as_in_the_oracle_binary(self) -> None:
        """Regression, 2026-09-14: the frontend ignored -dinitial-unique and
        -dunique-increment. The ghc binary initialises its unique supply from
        them after parsing flags (ghc/Main.hs:287); the driver did not, so its
        raw STG differed from the oracle's under those flags. Compared without
        -dsuppress-uniques, so the uniques themselves are checked.
        """
        ghc = oracle() / "bin" / "ghc"
        perturb = ["-dinitial-unique=987654", "-dunique-increment=13"]
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            srcs = copy_modules(t / "src")
            flags = ["-O1", *perturb, "-no-link", "-ddump-stg-final", "-ddump-to-file"]
            fe = run([str(FRONTEND), "--jstg-no-hook", *flags, "-outputdir", str(t / "fe"), *srcs], t / "src")
            self.assertEqual(fe.returncode, 0, fe.stderr)
            gh = run([str(ghc), "--make", *flags, "-outputdir", str(t / "gh"), *srcs], t / "src")
            self.assertEqual(gh.returncode, 0, gh.stderr)
            plain = run([str(ghc), "--make", "-O1", "-no-link", "-ddump-stg-final", "-ddump-to-file",
                         "-outputdir", str(t / "plain"), *srcs], t / "src")
            self.assertEqual(plain.returncode, 0, plain.stderr)
            # Control: the flags change the oracle binary's uniques at all.
            self.assertNotEqual(stg_dump(t / "gh" / "C4Rec.dump-stg-final"), stg_dump(t / "plain" / "C4Rec.dump-stg-final"))
            for m in MODULES:
                self.assertEqual(stg_dump(t / "fe" / f"{m}.dump-stg-final"), stg_dump(t / "gh" / f"{m}.dump-stg-final"),
                                 f"{m}: frontend uniques differ from the oracle binary's under {perturb}")

    def test_the_dump_comparison_can_fail(self) -> None:
        """Control: the timestamp filter removes only timestamps; -O0 and -O1 dumps still differ."""
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            srcs = copy_modules(t / "src")
            dumps = {}
            for level in LEVELS:
                r = run([str(FRONTEND), "--jstg-no-hook", level, "-no-link", "-ddump-stg-final", "-ddump-to-file",
                         "-dsuppress-uniques", "-outputdir", str(t / level), *srcs], t / "src")
                self.assertEqual(r.returncode, 0, r.stderr)
                dumps[level] = stg_dump(t / level / "C4Rec.dump-stg-final")
            self.assertNotEqual(dumps["-O0"], dumps["-O1"])
            self.assertIsNone(TIMESTAMP.match("Final STG:"))
            self.assertIsNotNone(TIMESTAMP.match("2026-09-14 03:02:00.706488 UTC"))


class FrontendRefusesAndFailsClosed(unittest.TestCase):
    def test_unmeasured_flags_are_refused_with_status_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            srcs = copy_modules(t / "src")
            # ``-g`` graduated from this set: debug info is
            # backend-transparent (Note [Debug info is
            # backend-transparent] in frontend/app/Main.hs), so the
            # oracle-identical acceptance below replaces the old refusal.
            # ``-fhpc`` graduated likewise: profiling/HPC ticks are
            # backend-transparent (Note [Profiling ticks are
            # backend-transparent] in frontend/app/Main.hs).
            for flag in (["-fobject-determinism"], ["-j2"]):
                with self.subTest(flag=flag):
                    r = run([str(FRONTEND), "--jstg-out", str(t / "jstg"), *flag, "-no-link",
                             "-outputdir", str(t / "out"), srcs[0]], t / "src")
                    self.assertEqual(r.returncode, 2, r.stderr)
                    self.assertIn("refused flags", r.stderr)
            ok = run([str(FRONTEND), "--jstg-out", str(t / "jstg"), "-O0", "-no-link",
                      "-outputdir", str(t / "out"), srcs[0]], t / "src")
            self.assertEqual(ok.returncode, 0, ok.stderr)
            g = run([str(FRONTEND), "--jstg-out", str(t / "jstgg"), "-g", "-O0", "-no-link",
                     "-outputdir", str(t / "outg"), srcs[0]], t / "src")
            self.assertEqual(g.returncode, 0, g.stderr)
            self.assertEqual([p.name for p in (t / "jstgg").iterdir()],
                             [f"{Path(srcs[0]).stem}.jstg.json"])
            with self.subTest(flag=["-fhpc"]):
                h = run([str(FRONTEND), "--jstg-out", str(t / "jstgh"), "-fhpc", "-O0", "-no-link",
                         "-outputdir", str(t / "outh"), srcs[0]], t / "src")
                self.assertEqual(h.returncode, 0, h.stderr)
                self.assertEqual([p.name for p in (t / "jstgh").iterdir()],
                                 [f"{Path(srcs[0]).stem}.jstg.json"])
            with self.subTest(flag=["-prof"]):
                # Accepted at flag level (never the exit-2 refusal);
                # GHC then reports its own missing-profiling-libraries
                # error exactly like the oracle binary does -- the
                # pinned oracle build ships no profiling libraries.
                p = run([str(FRONTEND), "--jstg-out", str(t / "jstgh"), "-prof", "-O0", "-no-link",
                         "-outputdir", str(t / "outh"), srcs[0]], t / "src")
                self.assertNotEqual(p.returncode, 2, p.stderr)
                self.assertNotIn("refused flags", p.stderr)
                self.assertIn("GHC-88719", p.stderr)

    def test_every_compiled_module_gets_a_document_even_when_up_to_date(self) -> None:
        """A second run over up-to-date outputs still recompiles and writes every document."""
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            srcs = copy_modules(t / "src")
            for attempt in range(2):
                jstg = t / "jstg"
                shutil.rmtree(jstg, ignore_errors=True)
                r = run([str(FRONTEND), "--jstg-out", str(jstg), "-O1", "-no-link",
                         "-outputdir", str(t / "out"), *srcs], t / "src")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(sorted(p.name for p in jstg.iterdir()),
                                 sorted(f"{m}.jstg.json" for m in MODULES), f"attempt {attempt}")


if __name__ == "__main__":
    unittest.main()
