# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round B2, finding 3: a link manifest that nests deeply is
refused by name, not by an uncaught host StackOverflowError -- and a JSTG
document deeper than that bound still compiles.

Freeze §7.3 N09 is tampered manifests, and freeze §1 lists a `StackOverflowError`
in the launcher and an undocumented exit status among the severe outcomes. The
launcher's JSON reader recursed with no depth bound: a JAR whose
`hs/main/P07TwoArgs.link.json` is `[` x 1,000,000 followed by `]` x 1,000,000 --
canonical JSON -- ended the launcher with exit 1 and
`java.lang.StackOverflowError at ghcjvm.rts.Json$Parser.array`, directly and
through the driver. USAGE documents 0, 2, 3, 4, 5, 6, 7 and 128+N; not 1.

The bound is on the manifest parse, not on the parser. `ghcjvm.rts.Json` is
shared: the compiler's `Reader` imports it and the compiler runs with the RTS JAR
on its classpath, so a limit inside the parser applies to JSTG documents too. A
first version put the limit there and the gate caught it -- the compiler refused
`N08JoinOverflow.jstg.json` with "V1.1: nesting deeper than 128 at offset 5723".
Measured 2026-09-16 over the whole corpus: 224 documents, the deepest 213 levels
(N08JoinOverflow at -O0), and four positive programs past 128 as well
(P04FloatLitCase and P04DoubleLitCase 164, P03SignedSweep 137). The two needs
cannot share one limit: the launcher overflows at 1,000 under `-Xss256k`, while
`test_deep_document_named.py` requires the compiler to refuse a document 50,000
cases deep with the frozen phrase "a document nests too deeply to compile",
which `Main` prints from `StackOverflowError`. So documents keep the unbounded
`Json.parse(bytes)`, whose depth freeze §11 declares as bounded by the Java
stack, and only the linker passes `Json.MAX_MANIFEST_DEPTH`.

`MAX_MANIFEST_DEPTH` is 128. Measured: real link manifests nest 7 deep; the
unbounded parser refused cleanly to depth 500 under `-Xss256k`, the smallest
stack any instrument uses, and overflowed at 1,000 (2,000 under `-Xss512k`,
5,000 under `-Xss1m`). So the bound is about 18 times above real manifests and
about 4 times below the smallest measured overflow.

This builds P07TwoArgs at -O1 once, then replaces that one manifest:
* 10,000 nested arrays, and 10,000 nested objects: exit 5, standard error names
  the manifest and the bound, and mentions no StackOverflowError. Also under
  `--jvm -Xss256k`, where the old parser overflowed at 1,000.
* at the bound, 128 levels: refused as `expected an object`, not by depth, so the
  limit is where it says it is.
* Control: the same JAR with its manifest untouched runs and prints the frozen
  output.
* A document deeper than the bound still compiles, with its depth asserted, so
  the case cannot silently stop exercising the property.

A parse refusal carries no file name of its own -- only `Json.obj` names its
input, and the parse happens inside its argument -- so the linker names the
manifest, as round A finding 7 requires of a deep input's refusal.

Not covered, as freeze §2 requires stating: one program and one level for the
manifest cases; the compiler's own depth, which is bounded by its Java stack and
declared (freeze §11); manifests tampered in other ways
(`test_static_chain.py`); whether a manifest the compiler can emit could ever
nest past 128, judged from the measured depth of 7 and not proved.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
CORPUS = ROOT / "oracle" / "0005" / "corpus" / "P07TwoArgs"
EXPECTED = ROOT / "oracle" / "0005" / "expected" / "P07TwoArgs-O1.out"
# A positive program whose documents are deeper than the manifest bound
# (measured 164 at both levels on 2026-09-16).
DEEP_DOCUMENT = ROOT / "oracle" / "0005" / "corpus" / "P04FloatLitCase"
MAX_MANIFEST_DEPTH = 128
DEEP = 10_000
TIMEOUT = 900
_WORK = tempfile.TemporaryDirectory()


def nested(depth: int, shape: str) -> bytes:
    """Canonical JSON nested `depth` deep: arrays, or single-key objects."""
    if shape == "array":
        return b"[" * depth + b"]" * depth
    return b'{"a":' * depth + b"0" + b"}" * depth


def depth_of(value) -> int:
    """The deepest nesting in a parsed JSON value, counted iteratively."""
    stack, most = [(value, 1)], 0
    while stack:
        item, d = stack.pop()
        most = max(most, d)
        if isinstance(item, dict):
            stack.extend((v, d + 1) for v in item.values())
        elif isinstance(item, list):
            stack.extend((v, d + 1) for v in item)
    return most


def build(program: Path, level: str, out: Path) -> Path:
    mods = sorted(str(p) for p in program.glob("*.hs") if p.name != "Main.hs")
    b = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry",
                       f"{program.name}.entry", level, *mods], timeout=TIMEOUT)
    if b.returncode != 0:
        raise AssertionError(f"{program.name} {level} build:\n{b.stderr[-3000:]}")
    return out / "program.jar"


class DeepManifest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.base = Path(_WORK.name)
        cls.jar = build(CORPUS, "-O1", cls.base / "out")
        cls.args = (CORPUS / "ARGS").read_text(encoding="utf-8").strip()
        with zipfile.ZipFile(cls.jar) as z:
            cls.manifest = next(n for n in z.namelist() if n.endswith(".link.json"))

    def tampered(self, name: str, body: bytes) -> Path:
        """A copy of the JAR whose one link manifest is `body` verbatim."""
        target = self.base / f"{name}.jar"
        with zipfile.ZipFile(self.jar) as z:
            entries = [(i, z.read(i.filename)) for i in z.infolist()]
        with zipfile.ZipFile(target, "w") as z:
            for info, data in entries:
                z.writestr(info, body if info.filename.endswith(".link.json") else data)
        return target

    def launch(self, jar: Path, *jvm: str):
        return procgroup.run([sys.executable, str(DRIVER), "run", *[x for o in jvm for x in ("--jvm", o)],
                              str(jar), "P07TwoArgs.entry", self.args], timeout=TIMEOUT)

    def test_a_deeply_nested_manifest_is_refused_by_name(self) -> None:
        for shape in ("array", "object"):
            for jvm in ((), ("-Xss256k",)):
                with self.subTest(shape=shape, jvm=jvm):
                    jar = self.tampered(f"deep-{shape}", nested(DEEP, shape))
                    r = self.launch(jar, *jvm)
                    self.assertNotIn("StackOverflowError", r.stderr)
                    self.assertEqual(r.returncode, 5, r.stderr[-2000:])
                    self.assertIn("ghc-jvm: load failed: ", r.stderr)
                    self.assertIn(self.manifest, r.stderr)
                    self.assertIn(f"nesting deeper than {MAX_MANIFEST_DEPTH}", r.stderr)

    def test_the_bound_is_where_it_says(self) -> None:
        """At the bound the manifest is refused for its content, not its depth."""
        r = self.launch(self.tampered("at-bound", nested(MAX_MANIFEST_DEPTH, "array")))
        self.assertEqual(r.returncode, 5, r.stderr[-2000:])
        self.assertIn("expected an object", r.stderr)
        self.assertNotIn("nesting deeper than", r.stderr)

    def test_an_untouched_manifest_still_runs(self) -> None:
        """Control."""
        with zipfile.ZipFile(self.jar) as z:
            body = z.read(self.manifest)
        r = self.launch(self.tampered("untouched", body))
        self.assertEqual((r.returncode, r.stdout.encode()), (0, EXPECTED.read_bytes()), r.stderr[-2000:])

    def test_a_document_deeper_than_the_bound_still_compiles(self) -> None:
        """The bound is on the manifest parse, not on the shared parser.

        With the limit inside the parser, the compiler refused real corpus
        documents: `N08JoinOverflow.jstg.json: V1.1: nesting deeper than 128`.
        """
        out = self.base / "deep-document"
        build(DEEP_DOCUMENT, "-O0", out)
        documents = sorted((out / "jstg").glob("*.jstg.json"))
        self.assertTrue(documents, "the build wrote no document")
        deepest = max(depth_of(json.loads(d.read_bytes())) for d in documents)
        self.assertGreater(deepest, MAX_MANIFEST_DEPTH,
                           f"{DEEP_DOCUMENT.name} no longer nests past the bound; it tests nothing")


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
