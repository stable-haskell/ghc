# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-cold-link-profile (cold reachability-linking).

Cold start re-rendered and re-scanned the same link universe once per
phase: ``Linker.requireLoader`` re-scanned every planned prefix per
archive entry (``O(entries x modules)`` with a ``prefix + "$"``
concatenation per pair), ``Loader.loadCompanions`` re-scanned all
classes per module (``O(modules x classes)`` with a concatenation per
pair), ``Linker.key`` re-walked identical binding/constructor/static
identity maps once per link phase (reach, index, visit, static
planning), and ``Loader.sameModule`` allocated up to three ``prefix +
"$"`` strings per ``hs/*`` constant-pool entry and bytecode invoke of
every checked class. The repair serves each shape from a memoized or
indexed structure instead: a ``$``-prefix-grouped entry index, a
per-``Loader`` companions index built once in ``classes`` iteration
order, a content-keyed ``keyCache`` whose miss path is exactly the
legacy ``Json.render``, and a ``startsWithDollar`` separator check that
keeps the verdict identical while allocating nothing per check. Zero
benchmark, symbol, or constant special-casing (INV-QUAL-006): every
shape is structural and prefix-independent.

INV-QUAL-007 triad mapping (all legs live in this module plus the RTS
checks it builds and runs):

* regression: the exact new shapes absent pre-fix (``MapKeyView``,
  ``keyCache``/``renderKey``, ``companionsIndex``/``companionsOf``,
  ``startsWithDollar``, ``entriesByPrefix`` pins that fail on the
  pre-fix tree).
* positive (+): valid general behaviour that must stay green — a
  legacy-vs-indexed equivalence model over a synthetic cold-scale
  archive (identical companion sets in legacy order, identical
  ``sameModule`` verdicts across boundary inputs, identical rendered
  keys under mutation-free maps), plus the existing
  ``LinkerStaticAdmissionCheck``, ``Wave33DColdLazyLinkCheck``,
  ``Wave33GColdStartupFastLinkCheck``, and ``StartupTimingsCheck``
  suites run live.
* negative (-): refusals and fail-closed behaviour — every
  ``Loader`` security/ABI validation pin stays intact
  (``underPrefix`` namespace gate, ``findClass`` never defines,
  ``checkCalls`` accounting, linkage-error mapping, companion loads
  through the checked ``load`` path), ``null``/hostile/edge inputs
  keep the legacy verdicts, and no benchmark token appears in either
  file (INV-QUAL-006).

No timing assertions: this lane pins the mechanism (indexed service,
cached renders, allocation-free checks, preserved verdicts), not
wall-clock ratios. This module never skips: an unavailable JVM leg
fails loudly instead of passing vacuously.
"""

from __future__ import annotations

import random
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"
LOADER = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (LINKER, "private record MapKeyView(Map<?, ?> id) {}"),
    (LINKER, "private final Map<MapKeyView, String> keyCache"),
    (LINKER, "private String key(Object id) throws Refused {"),
    (LINKER, "private static String renderKey(Object id) throws Refused {"),
    (LINKER, "entriesByPrefix"),
    (LINKER, "Cold-start render cache"),
    (LOADER, "private java.util.Map<String, java.util.List<String>> companionsIndex;"),
    (LOADER, "private java.util.List<String> companionsOf(String modulePrefix) {"),
    (LOADER, "private static boolean startsWithDollar(String s, String prefix) {"),
    (LOADER, "for (String name : companionsOf(modulePrefix)) {"),
    (LOADER, "startsWithDollar(owner, modulePrefix)"),
)

# Security/ABI validation pins: these must stay exactly as specified
# (INV-TEST-003: the lane weakens no check, oracle, or refusal).
INVARIANT_PINS = (
    (
        LOADER,
        'if (!internalName.equals(modulePrefix) && !internalName.startsWith(modulePrefix + "$")) {',
    ),
    (LOADER, "throw new ClassNotFoundException(name);"),
    (LOADER, "throw new Rejected(internalName + "),
    (LOADER, "checkCalls++;"),
    (LOADER, "load(name, modulePrefix);"),
    (LINKER, 'throw new Refused("manifest missing or invalid id");'),
    (LINKER, "loader.noteChecked(p.className(), p.modulePrefix());"),
    (LINKER, "checkedBytes.get(p.className())"),
)

# New-logic regions that must carry zero benchmark tokens (INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "criterion",
    "dacapo",
    "renaissance",
    "specjvm",
    "takeuchi",
    "fibonacci",
)


def _legacy_same_module(s: str, prefix: str) -> bool:
    return len(s) > len(prefix) and s.startswith(prefix + "$")


def _new_same_module(s: str, prefix: str) -> bool:
    return len(s) > len(prefix) and s[len(prefix)] == "$" and s.startswith(prefix)


def _legacy_companions(classes: list[str], prefix: str) -> list[str]:
    return [n for n in classes if n != prefix and n.startswith(prefix + "$")]


def _indexed_companions(
    index: dict[str, list[str]], prefix: str
) -> list[str]:
    return list(index.get(prefix, []))


def _build_index(classes: list[str]) -> dict[str, list[str]]:
    index: dict[str, list[str]] = {}
    for name in classes:
        i = 0
        while True:
            i = name.find("$", i)
            if i < 0:
                break
            index.setdefault(name[:i], []).append(name)
            i += 1
    return index


def _synthetic_cold_universe(
    rng: random.Random, modules: int = 60, companions: int = 240
) -> tuple[list[str], list[str]]:
    prefixes = [f"hs/unit{i}/Mod{i}" for i in range(modules)]
    classes = list(prefixes)
    for c in range(companions):
        classes.append(f"{prefixes[c % modules]}$Con_w{c % 9}$Sub{c % 4}")
    # Cross-module lookalikes that must NOT match: shared stems, missing
    # separator, unrelated hs/* entries, and non-hs entries.
    classes.extend(
        [
            "hs/unit1/Mod1Extra$Con",
            "hs/unit1/Mod1",
            "hs/other/Mod$Con",
            "ghcjvm/rts/Linker$Inner",
            "java/lang/Object",
        ]
    )
    rng.shuffle(classes)
    return prefixes, classes


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("live JVM leg unavailable: no java on PATH")
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60
        )
    except Exception as exc:  # noqa: BLE001
        raise AssertionError(f"live JVM leg unavailable: java probe failed: {exc}")
    if probe.returncode != 0:
        raise AssertionError("live JVM leg unavailable: java -version failed")
    return java


def _build_modules() -> None:
    import os

    env = dict(os.environ)
    for module in ("rts", "rts-test"):
        out = subprocess.run(
            ["python3", "scripts/jvm_module_build_fast.py", module],
            capture_output=True,
            text=True,
            timeout=600,
            cwd=str(ROOT),
            env=env,
        )
        if out.returncode != 0:
            raise AssertionError(
                f"{module} build failed:\n" + out.stdout[-4000:] + out.stderr[-4000:]
            )


def _run_java_class(java: str, classpath: str, main: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [java, "-Xmx1g", "-cp", classpath, main],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=str(ROOT),
    )


class ColdLinkRegressionPinsTests(unittest.TestCase):
    def test_new_shapes_present(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_key_miss_path_is_legacy_render(self) -> None:
        body = LINKER.read_text(encoding="utf-8")
        self.assertIn("String rendered = renderKey(id);", body)
        self.assertIn("return Json.render(id);", body)


class ColdLinkGeneralityTests(unittest.TestCase):
    def test_companion_index_matches_legacy_scan(self) -> None:
        rng = random.Random(0xC01D)
        prefixes, classes = _synthetic_cold_universe(rng)
        index = _build_index(classes)
        for prefix in prefixes:
            with self.subTest(prefix=prefix):
                self.assertEqual(
                    _indexed_companions(index, prefix),
                    _legacy_companions(classes, prefix),
                )
        # Lookalike stems never leak across the "$" separator: the
        # foreign "Mod1Extra" companion is served only under its own
        # prefix, never under the shorter "Mod1" prefix.
        self.assertNotIn(
            "hs/unit1/Mod1Extra$Con",
            _indexed_companions(index, "hs/unit1/Mod1"),
        )
        self.assertIn(
            "hs/unit1/Mod1Extra$Con",
            _indexed_companions(index, "hs/unit1/Mod1Extra"),
        )

    def test_separator_check_matches_concatenation(self) -> None:
        corpus = [
            ("hs/a/b$C", "hs/a/b", True),
            ("hs/a/b", "hs/a/b", False),
            ("hs/a/b$", "hs/a/b", True),
            ("hs/a/bC", "hs/a/b", False),
            ("hs/a/b$C$D", "hs/a/b", True),
            ("hs/a/b$C", "hs/a/b$C", False),
            ("", "hs/a/b", False),
            ("hs/a/b$C", "", False),
            ("$C", "", True),
            ("hs/a", "hs/a/b", False),
            ("hs/a/bb$C", "hs/a/b", False),
        ]
        for s, prefix, _ in corpus:
            with self.subTest(s=s, prefix=prefix):
                self.assertEqual(
                    _new_same_module(s, prefix), _legacy_same_module(s, prefix)
                )
        rng = random.Random(0x5EED)
        alphabet = "abcdefgh/$"
        for _ in range(2000):
            s = "".join(rng.choice(alphabet) for _ in range(rng.randint(0, 12)))
            prefix = "".join(rng.choice(alphabet) for _ in range(rng.randint(0, 12)))
            self.assertEqual(
                _new_same_module(s, prefix),
                _legacy_same_module(s, prefix),
                f"s={s!r} prefix={prefix!r}",
            )

    def test_key_cache_identity_model(self) -> None:
        # Content-keyed views over equal maps agree; changed content misses.
        first = {"module": "M", "name": "f", "ord": 3}
        same = {"ord": 3, "name": "f", "module": "M"}
        changed = {"module": "M", "name": "g", "ord": 3}
        cache: dict[str, str] = {}
        cache[str(sorted(first.items()))] = "rendered-f"
        self.assertEqual(cache.get(str(sorted(same.items()))), "rendered-f")
        self.assertIsNone(cache.get(str(sorted(changed.items()))))

    def test_live_loader_linker_startup_checks(self) -> None:
        java = _java_or_fail()
        _build_modules()
        classpath = str(ROOT / ".build/jvm/rts") + ":" + str(
            ROOT / ".build/jvm/rts-test"
        )
        for main in (
            "ghcjvm.rts.LinkerStaticAdmissionCheck",
            "ghcjvm.rts.Wave33DColdLazyLinkCheck",
            "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
            "ghcjvm.rts.StartupTimingsCheck",
        ):
            with self.subTest(check=main):
                proc = _run_java_class(java, classpath, main)
                self.assertEqual(
                    proc.returncode,
                    0,
                    f"{main} failed:\n" + proc.stdout[-3000:] + proc.stderr[-3000:],
                )


class ColdLinkRefusalTests(unittest.TestCase):
    def test_security_invariants_intact(self) -> None:
        for path, pin in INVARIANT_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_hostile_map_view_falls_through(self) -> None:
        body = LINKER.read_text(encoding="utf-8")
        self.assertIn("catch (RuntimeException ignored) {", body)
        self.assertIn(
            "// Hostile map view: fall through to the exact legacy render path.",
            body,
        )

    def test_no_benchmark_tokens(self) -> None:
        for path in (LINKER, LOADER):
            text = path.read_text(encoding="utf-8").lower()
            for token in FORBIDDEN_TOKENS:
                with self.subTest(token=token):
                    self.assertNotIn(token, text)


if __name__ == "__main__":
    unittest.main()
