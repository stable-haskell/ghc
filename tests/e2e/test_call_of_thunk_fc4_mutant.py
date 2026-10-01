# SPDX-License-Identifier: Apache-2.0
"""CT-2: the FC-4 target-rep mutant (M-D) stays killed by CompilerAbiCheck.

CALL-OF-THUNK admits a top-level THUNK/CAF call only when the target can
evaluate to a function value (exactly one LIFTED/BOXED rep; FC-4). The M-D
mutant disables that guard (``if (false)`` on the refusal in
``Admission.thunkCallArgs``); the committed FC-4 checks (FNpe fixture:
int-rep THUNK ``t`` called by ``bad``) must go RED. The reviewer executed
this mutant on the merged tree (3 FAIL); this test replays it on every run
so the guard cannot silently rot: a surviving mutant means ill-typed JSTG
(a non-function thunk applied to arguments) would link.

Method (production tree untouched): copy ``jvm/compiler/src`` to a scratch
dir, apply the one-line edit, rebuild with host javac (``--release 25
-Xlint:all -Werror``, mirroring ``scripts/jvm_module_build_fast.py``), and
run ``ghcjvm.compiler.CompilerAbiCheck`` with the mutant classes first on
the classpath. The kill is pinned to exactly the three FC-4 FAIL names --
no other failure may appear or disappear.

CT-2 second half (dead local-void rule) is documented, not tested: the
unariser globalises State# actuals, so the local rule never fires on GHC
output; it stays as defense-in-depth (see the CT-2 note on
``thunkCallArgs``). No handcrafted-JSTG local-VOID test is committed.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

TIMEOUT = 600

# Exact M-D edit: the FC-4 guard condition becomes `false`. The anchor must
# occur exactly once in the production source; any drift fails the test
# (fail-closed) instead of silently testing nothing.
ANCHOR = ("if (target.size() != 1 || (target.get(0).kind() != Rep.Kind.LIFTED"
          " && target.get(0).kind() != Rep.Kind.BOXED)) {")
MUTANT_LINE = "if (false) { // M-D: FC-4 guard disabled"

# The kill signature, measured on the M-D scratch run: exactly these three
# FAIL names, and nothing else, with a non-zero exit.
EXPECTED_FAILS = (
    "FC-4: refused fun-value refuses bad for its thunk call",
    "FC-4: refused fun-value refuses user with a reason",
    "FC-4: refused fun-value refuses the user link",
)

ADMISSION_REL = Path("jvm/compiler/src/ghcjvm/compiler/Admission.java")


def build_root() -> Path:
    import build_root_guard  # noqa: E402

    return build_root_guard.resolve_build_root(ROOT)


def java_home_bin(tool: str) -> str:
    home = os.environ.get("JAVA_HOME")
    assert home, "JAVA_HOME is not set"
    return str(Path(home) / "bin" / tool)


def fail_names(output: str) -> list[str]:
    # `FAIL <name>: <detail>`; names themselves contain ": ", so match the
    # known names by prefix instead of splitting.
    names = []
    for line in output.splitlines():
        if line.startswith("FAIL "):
            body = line[len("FAIL "):]
            hit = [n for n in EXPECTED_FAILS if body == n or body.startswith(n + ": ")]
            names.append(hit[0] if hit else body)
    return names


def run_abi_check(cp: list[Path]) -> subprocess.CompletedProcess:
    return procgroup.run(
        [java_home_bin("java"), "-cp", os.pathsep.join(str(p) for p in cp),
         "ghcjvm.compiler.CompilerAbiCheck"],
        capture_output=True, text=True, timeout=TIMEOUT)


class Fc4Mutant(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.br = build_root()
        for mod in ("rts", "compiler", "compiler-test"):
            assert (cls.br / "jvm" / mod).is_dir(), f"module classes missing: {cls.br / 'jvm' / mod}"
        src = (ROOT / ADMISSION_REL).read_text(encoding="utf-8")
        hits = src.count(ANCHOR)
        assert hits == 1, f"M-D anchor occurs {hits}x, want exactly once"

    def test_baseline_compiler_abi_check_is_green(self) -> None:
        br = self.br
        r = run_abi_check([br / "jvm" / "rts", br / "jvm" / "compiler",
                           br / "jvm" / "compiler-test"])
        out = (r.stdout or "") + (r.stderr or "")
        self.assertEqual(r.returncode, 0, f"baseline is RED; mutant kill would be vacuous:\n{out[-3000:]}")
        self.assertNotIn("FAIL ", out)

    def test_fc4_guard_disabled_is_killed_by_exactly_the_fc4_checks(self) -> None:
        br = self.br
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-fc4m-") as tmp:
            scratch = Path(tmp)
            shutil.copytree(ROOT / "jvm" / "compiler" / "src", scratch / "src")
            target = scratch / "src" / "ghcjvm" / "compiler" / "Admission.java"
            text = target.read_text(encoding="utf-8")
            self.assertEqual(text.count(ANCHOR), 1, "M-D anchor drifted in scratch copy")
            target.write_text(text.replace(ANCHOR, MUTANT_LINE), encoding="utf-8")
            classes = scratch / "classes"
            classes.mkdir()
            sources = sorted((scratch / "src").rglob("*.java"), key=lambda p: p.as_posix())
            self.assertTrue(sources, "no .java sources in scratch copy")
            javac = procgroup.run(
                [java_home_bin("javac"), "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(classes), "-cp", str(br / "jvm" / "rts"),
                 *(str(p) for p in sources)],
                capture_output=True, text=True, timeout=TIMEOUT)
            javac_out = (javac.stdout or "") + (javac.stderr or "")
            self.assertEqual(javac.returncode, 0, f"mutant javac failed:\n{javac_out[-3000:]}")
            r = run_abi_check([classes, br / "jvm" / "rts", br / "jvm" / "compiler-test"])
            out = (r.stdout or "") + (r.stderr or "")
            fails = fail_names(out)
            # The kill log travels with the test: quote it on success too.
            print(f"\nM-D kill: rc={r.returncode} fails={fails}")
            self.assertNotEqual(r.returncode, 0, "M-D SURVIVED: mutant CompilerAbiCheck is green")
            self.assertEqual(fails, list(EXPECTED_FAILS),
                             f"M-D kill signature drifted:\n{out[-3000:]}")


if __name__ == "__main__":
    unittest.main()
