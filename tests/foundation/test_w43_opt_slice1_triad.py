# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 1 (selector known-unevaluated shorten).

Wave 43 general lazy-structure optimization (INV-QUAL-006): the three hot
selector entry sites (``Selector.enter``, ``Thunk.forceDirect``, and
``Thunk.enterForCaseReturnSlow``) each read the selector slot and observe
``UNEVAL_SENTINEL`` immediately before shortening. The old shape then
re-acquired the same slot inside ``tryShorten`` -- a second
``isSingleCarrierFast`` poll (``Thread.currentThread`` plus two speculation
invokers) and a second slot load on every selector entry along lazy
recursive structures. The new ``tryShortenKnownUnevaluated`` lends the
caller's fresh observation, so the hit path (target settled, field settled)
publishes with one poll total; the miss path re-reads the slot once and
reports the settled state exactly like ``tryShorten``.

Positive (+): the Note exists with See references at all three call sites,
``tryShorten`` delegates to the new helper, the constructor keeps its
single-read path, the hit path performs zero additional acquires, no
benchmark/symbol special-casing exists in the touched regions, Wave42 C2
budgets stay satisfied, and selector shorten semantics stay identical live
via ``Wave33OThunkUnwrapAndPublishFastCheck`` (default and fastRuntime).

Negative (-): the miss path re-reads once (a concurrent publish that cleared
the target reports settled instead of faulting), the constructor still
rejects null targets and negative indices, and out-of-range / lazy fields
stay lazy (fail closed, never a raw-thunk publish).

Regression: the pre-fix shape (entry sites calling ``tryShorten()`` after a
fresh ``UNEVAL_SENTINEL`` read) is gone -- this file fails on it -- while
``tryShorten`` itself is preserved for the constructor and compat callers,
and the neighboring Wave42 checks stay green.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
NOTE_TITLE = "W43 Selector Known-Unevaluated Shorten"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _classes_dirs() -> tuple[Path, Path] | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm",
        Path("/tmp/wo-w43-size"),
    ):
        rts = cand / "rts"
        tst = cand / "rts-test"
        if (rts / "ghcjvm" / "rts" / "Fiber.class").exists() and (
            tst / "ghcjvm" / "rts" / "Wave33OThunkUnwrapAndPublishFastCheck.class"
        ).exists():
            return (rts, tst)
    return None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    cmd = [str(java)]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        timeout=300,
    )


class Slice1SourcesPresent(unittest.TestCase):
    """Positive (+): the W43 known-unevaluated shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "Thunk.java").is_file())
        self.assertTrue(
            (RTS_TEST / "Wave33OThunkUnwrapAndPublishFastCheck.java").is_file()
        )

    def test_note_and_see_references(self) -> None:
        text = _read("Thunk.java")
        self.assertIn("Note [" + NOTE_TITLE + "]", text)
        # Javadoc plus one See per lending call site (enter + 2 loops);
        # the prefix form tolerates javadoc line wrapping of the title.
        self.assertGreaterEqual(text.count("See Note [W43"), 4)

    def test_new_method_and_delegation(self) -> None:
        text = _read("Thunk.java")
        self.assertIn("public boolean tryShortenKnownUnevaluated()", text)
        # tryShorten keeps its contract and delegates the unevaluated arm.
        body = text.split("public boolean tryShorten()")[1].split(
            "Note [" + NOTE_TITLE + "]"
        )[0]
        self.assertIn("slotAcquire()", body)
        self.assertIn("return tryShortenKnownUnevaluated();", body)
        # The constructor (fresh object, no lent read) keeps tryShorten.
        ctor = text.split("public Selector(Info info, Object target, int fieldIndex)")[1].split(
            "public int fieldIndex()"
        )[0]
        self.assertIn("tryShorten();", ctor)

    def test_hit_path_skips_reread(self) -> None:
        # Measurable core of the slice: from method entry to the publish,
        # the hit path performs zero additional slot acquires -- the
        # caller's lent UNEVAL_SENTINEL read is the only poll.
        text = _read("Thunk.java")
        new = text.split("public boolean tryShortenKnownUnevaluated()")[1].split(
            "public Object peekField()"
        )[0]
        hit_path = new.split("publish(field);")[0]
        self.assertIn("unwrapWhnfCon(slot0)", hit_path)
        self.assertNotIn("slotAcquire", hit_path)

    def test_lending_call_sites(self) -> None:
        text = _read("Thunk.java")
        # Definition, tryShorten delegation, three lending sites, and the
        # enter-fallthrough comment -- no other callers may exist.
        self.assertEqual(text.count("tryShortenKnownUnevaluated()"), 6)
        self.assertEqual(
            text.count("if (sel.tryShortenKnownUnevaluated())"), 2
        )
        self.assertEqual(text.count("if (tryShortenKnownUnevaluated())"), 1)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched regions dispatch only on closure/stack
        # shape, never on benchmark, symbol, or posture names.
        text = _read("Thunk.java")
        start = text.index("public boolean tryShorten()")
        end = text.index("public Object peekField()")
        region = text[start:end]
        for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()"):
            self.assertNotIn(token, region, token)


class Slice1GatesIntact(unittest.TestCase):
    """Negative (-) + regression: failure stays closed, old shape is gone."""

    def test_miss_path_revalidates_once(self) -> None:
        # Fail closed: a concurrent publish between the lent read and the
        # peek clears slot0, so the peek misses and this single re-read
        # reports settled instead of faulting on the cleared target.
        text = _read("Thunk.java")
        new = text.split("public boolean tryShortenKnownUnevaluated()")[1].split(
            "public Object peekField()"
        )[0]
        tail = new.split("publish(field);")[1]
        self.assertIn("Object cur = slotAcquire();", tail)
        self.assertIn("decodeState(cur) == INDIRECTION", tail)

    def test_ctor_guards_intact(self) -> None:
        text = _read("Thunk.java")
        ctor = text.split("public Selector(Info info, Object target, int fieldIndex)")[1].split(
            "public int fieldIndex()"
        )[0]
        self.assertIn("throw new NullPointerException", ctor)
        self.assertIn("throw new IllegalArgumentException", ctor)

    def test_out_of_range_and_lazy_fields_stay_lazy(self) -> None:
        text = _read("Thunk.java")
        new = text.split("public boolean tryShortenKnownUnevaluated()")[1].split(
            "public Object peekField()"
        )[0]
        self.assertIn("fieldIndex < con.refCount()", new)
        self.assertIn("field != null", new)
        self.assertIn("!(field instanceof Thunk)", new)

    def test_old_double_acquire_gone(self) -> None:
        # Regression: the pre-fix shape re-acquired the slot at the entry
        # sites. All three now lend their fresh UNEVAL_SENTINEL read.
        text = _read("Thunk.java")
        self.assertNotIn("if (sel.tryShorten())", text)
        self.assertNotIn("if (tryShorten())", text)
        selector = text.split("public static final class Selector extends Thunk")[1].split(
            "public static final class SelectorFrame"
        )[0]
        self.assertNotIn("tryShorten())", selector.replace(
            "tryShortenKnownUnevaluated())", ""
        ))


class Slice1LiveCheck(unittest.TestCase):
    """Live legs: selector semantics plus neighboring Wave42 budgets."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> tuple[Path, Path]:
        if self.dirs is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts + .build/jvm/rts-test); static legs above still ran"
            )
        assert self.dirs is not None
        return self.dirs

    def _assert_green(self, main: str, fast: bool) -> None:
        rts, tst = self._require_live()
        proc = _run_java_check(rts, tst, main, fast=fast)
        self.assertEqual(
            proc.returncode,
            0,
            f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )

    def test_selector_semantics_default(self) -> None:
        """Wave33O selector enter/forceDirect shorten paths, default mode."""
        self._assert_green(
            "ghcjvm.rts.Wave33OThunkUnwrapAndPublishFastCheck", fast=False
        )

    def test_selector_semantics_fast(self) -> None:
        """Wave33O selector enter/forceDirect shorten paths, fastRuntime."""
        self._assert_green(
            "ghcjvm.rts.Wave33OThunkUnwrapAndPublishFastCheck", fast=True
        )

    def test_wave42_budgets_stay_green(self) -> None:
        for main, fast in (
            ("ghcjvm.rts.Wave42HotPathC2BudgetCheck", False),
            ("ghcjvm.rts.Wave42HotPathC2BudgetCheck", True),
            ("ghcjvm.rts.Wave42DirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42DirectForceBudgetCheck", True),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", True),
            ("ghcjvm.rts.Wave42PapSaturationFastpathCheck", False),
            ("ghcjvm.rts.Wave42PapSaturationFastpathCheck", True),
            ("ghcjvm.rts.Wave42CapabilityInlineBudgetCheck", False),
            ("ghcjvm.rts.ThunkClaimReserveFailureCheck", False),
            ("ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck", False),
        ):
            with self.subTest(check=main, fast=fast):
                self._assert_green(main, fast=fast)


if __name__ == "__main__":
    unittest.main()
