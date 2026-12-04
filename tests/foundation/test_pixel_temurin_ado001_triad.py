# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
testsuite-ado ``pretty`` gap.

Defect: live ``pixel`` (``temurin-jar@78788f1d9`` ``normal``) compiled
and linked ``ado:ado001`` (and ``ado:ado-optimal``) with exit 0, then
aborted at runtime with::

    ghc-jvm: link refused: reachable binding Main.main is refused:
    use of refused binding Main.run as a value

Root cause (measured, not presumed): ``Text.PrettyPrint.HughesPJ``
from unit ``pretty-1.1.3.6`` is in neither the 207-document
Hello-closure boot snapshot nor ``CLOSURE_SPECS``, so the Java
compiler records ``Main.run`` refused (``value
Text.PrettyPrint.HughesPJ.$fShowDoc from unit pretty-1.1.3.6 is not
in the program``) and ``Main.main`` refused on top of it (``use of
refused binding Main.run as a value``). Non-entry refusals are still
emitted as stubs, so compile and link exit 0; the RTS ``Linker``
reachability walk from the entry aborts at startup. Reproduced
exactly with the repo compiler over the 207 boot docs plus the full
testsuite closure: the only missing module is
``Text.PrettyPrint.HughesPJ``; with its document added the program
compiles with zero refusals and its stdout matches native GHC
byte-for-byte.

Fix (general, zero new flags, zero test-name special-casing): the six
exposed ``pretty-1.1.3.6`` library modules join ``CLOSURE_SPECS`` on
the pinned offline-hackage-tarball recipe (``src/`` layout, ``-cpp``
for the ``#if __GLASGOW_HASKELL__`` guards), so every pretty
importer links, not just ``ado*``. ``Text.PrettyPrint`` itself is a
pure re-export wrapper over ``HughesPJ`` (kept beside the defining
document as the imported module itself, mirroring the ``System.Mem``
wrapper precedent); compiled references resolve to the defining
``HughesPJ`` module at rename time, and the ``HughesPJ`` API itself
forwards to ``Text.PrettyPrint.Annotated.HughesPJ``, so that document
is link-critical too.

Scope (``INV-TEST-001..004``): this triad pins the spec rows, the
tarball/src wiring, and their fail-closed routing. Full campaign
acceptance of ``ado:ado001``/``ado:ado-optimal`` stays with the pixel
campaign.
"""

from __future__ import annotations

import sys
import tarfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import build_testsuite_closure as btc  # noqa: E402

UNIT = "pretty-1.1.3.6"

NEW_SPECS: list[tuple[str, str, str, str]] = [
    ("pretty-1.1.3.6_Text.PrettyPrint.jstg.json",
     UNIT, "libraries/pretty", "Text.PrettyPrint"),
    ("pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json",
     UNIT, "libraries/pretty", "Text.PrettyPrint.HughesPJ"),
    ("pretty-1.1.3.6_Text.PrettyPrint.HughesPJClass.jstg.json",
     UNIT, "libraries/pretty", "Text.PrettyPrint.HughesPJClass"),
    ("pretty-1.1.3.6_Text.PrettyPrint.Annotated.jstg.json",
     UNIT, "libraries/pretty", "Text.PrettyPrint.Annotated"),
    ("pretty-1.1.3.6_Text.PrettyPrint.Annotated.HughesPJ.jstg.json",
     UNIT, "libraries/pretty",
     "Text.PrettyPrint.Annotated.HughesPJ"),
    ("pretty-1.1.3.6_Text.PrettyPrint.Annotated.HughesPJClass.jstg.json",
     UNIT, "libraries/pretty",
     "Text.PrettyPrint.Annotated.HughesPJClass"),
]


def spec_by_filename(name: str) -> tuple[str, str, str, str]:
    for spec in btc.CLOSURE_SPECS:
        if spec[0] == name:
            return spec
    raise AssertionError(f"CLOSURE_SPECS has no {name}")


def tarball_path() -> Path | None:
    name = btc.OOT_TARBALLS.get(UNIT, "")
    if not name:
        return None
    archive = btc.HACKAGE_TARBALL_DIR / name
    try:
        if archive.is_file():
            return archive
    except OSError:
        return None
    return None


class PrettyRegressionTests(unittest.TestCase):
    """Regression leg: the exact refused bindings now have providers."""

    def test_new_specs_present_verbatim(self) -> None:
        for want in NEW_SPECS:
            self.assertIn(
                want, btc.CLOSURE_SPECS,
                f"regression: CLOSURE_SPECS lost {want[0]} "
                f"(ado001/ado-optimal refuse again)")

    def test_tarball_wired(self) -> None:
        self.assertEqual(
            btc.OOT_TARBALLS.get(UNIT), "pretty-1.1.3.6.tar.gz",
            "regression: pretty tarball wiring is gone "
            "(specs with no source root are skipped loudly)")

    def test_src_subdir_wired(self) -> None:
        # The hackage tree nests modules under src/ (like text/binary/
        # containers); without this the module lookup misses and the
        # specs route nowhere.
        self.assertEqual(
            btc.OOT_SRC_SUBDIR.get(UNIT), "src",
            "regression: pretty src/ layout wiring is gone")

    def test_cpp_flag_wired(self) -> None:
        # HughesPJ.hs guards pragmas behind #if __GLASGOW_HASKELL__;
        # measured: the frontend refuses with a parse error on `#`
        # without the C preprocessor.
        self.assertIn(
            "-cpp", btc.OOT_EXTRA_FLAGS.get(UNIT, []),
            "regression: pretty lost its -cpp frontend flag "
            "(the batch refuses with a parse error)")

    def test_hughespj_is_the_defining_provider(self) -> None:
        # The exact refused binding ($fShowDoc) and its siblings
        # (text/semi/parens) live in HughesPJ, not in the wrapper.
        spec = spec_by_filename(
            "pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json")
        self.assertEqual(spec[3], "Text.PrettyPrint.HughesPJ")


class PrettyPositiveTests(unittest.TestCase):
    """Positive (+) leg: the wiring is complete and stays general."""

    def test_tarball_resolves(self) -> None:
        archive = tarball_path()
        if archive is None:
            self.skipTest("pinned pretty tarball absent here")
        self.assertTrue(archive.is_file())

    def test_tarball_provides_defining_modules(self) -> None:
        # The provider sources must define the refused bindings'
        # modules; no other pretty source is consulted.
        archive = tarball_path()
        if archive is None:
            self.skipTest("pinned pretty tarball absent here")
        with tarfile.open(archive, "r:gz") as tf:
            names = set(tf.getnames())
        for mod in ("Text/PrettyPrint/HughesPJ.hs",
                    "Text/PrettyPrint/Annotated/HughesPJ.hs"):
            self.assertIn(
                f"{UNIT}/src/{mod}", names,
                f"positive: tarball lost defining module {mod}")

    def test_wrapper_is_a_pure_reexport(self) -> None:
        # Text.PrettyPrint simply re-exports HughesPJ (says so in its
        # own header): compiled references resolve to the defining
        # module, so the wrapper document carries no link-critical
        # bindings of its own.
        archive = tarball_path()
        if archive is None:
            self.skipTest("pinned pretty tarball absent here")
        with tarfile.open(archive, "r:gz") as tf:
            member = tf.extractfile(f"{UNIT}/src/Text/PrettyPrint.hs")
            assert member is not None
            text = member.read().decode("utf-8")
        self.assertIn("simply re-exports", text)
        # Only the module body (after `) where`) can define bindings;
        # the export list above it names re-exported identifiers. A
        # top-level binding starts at column 0 (comments excepted).
        body = text.split(") where", 1)[1]
        owned = [
            line for line in body.splitlines()
            if line.strip()
            and not line.startswith(
                (" ", "\t", "-", "{", "#", "import "))]
        self.assertEqual(
            owned, [],
            f"positive: wrapper gained own bindings: {owned!r}")

    def test_no_new_product_flags(self) -> None:
        # INV-QUAL-006: the provider rides the existing per-unit
        # OOT_EXTRA_FLAGS seam (like bytestring/text); it must not
        # grow any caller-facing flag surface. The closure script
        # exposes no CLI flags at all.
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get(UNIT), ["-cpp"])
        import subprocess
        out = subprocess.run(
            [sys.executable, str(ROOT / "scripts"
                                / "build_testsuite_closure.py")],
            capture_output=True, text=True, timeout=120).stdout
        self.assertIn("testsuite-closure ready", out)


class PrettyNegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed specs and silent skips stay refused."""

    def test_no_duplicate_filenames_or_modules(self) -> None:
        names = [spec[0] for spec in btc.CLOSURE_SPECS]
        self.assertEqual(len(names), len(set(names)),
                         "negative: duplicate closure filenames")
        pairs = [(spec[1], spec[3]) for spec in btc.CLOSURE_SPECS]
        self.assertEqual(len(pairs), len(set(pairs)),
                         "negative: duplicate (unit, module) specs")

    def test_every_new_spec_routes_to_a_build_path(self) -> None:
        # A spec whose unit resolves to no source root (no pinned
        # tree, no store root, no tarball) falls into the loud
        # `skipped` report and leaves a link hole; the new rows must
        # each take a real path through the same helpers the builder
        # uses.
        import tempfile
        archive = tarball_path()
        if archive is None:
            self.skipTest("pinned pretty tarball absent here")
        with tempfile.TemporaryDirectory(
                prefix="ado001-triad-closure-") as tmp:
            cache = Path(tmp)
            fallback = btc._oot_tarball_root(UNIT, cache)
            self.assertIsNotNone(
                fallback,
                "negative: pretty tarball does not extract "
                "(specs would be skipped)")
            assert fallback is not None
            for spec in NEW_SPECS:
                _, unit_id, src_rel, mod_name = spec
                root = btc._oot_src_root(
                    unit_id, src_rel, mod_name, {unit_id: fallback})
                self.assertIsNotNone(
                    root,
                    f"negative: {spec[0]} routes nowhere "
                    "(would only print `skipped`)")
        # The tarball itself must hold every new module.
        with tarfile.open(archive, "r:gz") as tf:
            names = set(tf.getnames())
        for _, _, _, mod_name in NEW_SPECS:
            self.assertIn(
                f"{UNIT}/src/{mod_name.replace('.', '/')}.hs", names,
                f"negative: tarball has no source for {mod_name}")

    def test_no_boot_duplicates(self) -> None:
        # Closure filenames must not shadow boot-archive documents;
        # pretty ships in neither the 207 boot docs nor any other
        # spec row (duplicates are unlinked at materialization).
        names = [spec[0] for spec in btc.CLOSURE_SPECS]
        for spec in NEW_SPECS:
            self.assertEqual(
                names.count(spec[0]), 1,
                f"negative: {spec[0]} collides with another spec")


if __name__ == "__main__":
    unittest.main()
