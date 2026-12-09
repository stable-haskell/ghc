#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pixel w254: pinned ``-package stm``/``containers``/``text`` staging + GHC CLI banner conformance.

Strategic Pivot Item 3(c): ``~49`` pixel tests die as ``compiler
adapter: unsupported compiler flag ... -package stm`` (likewise
``-package containers`` / ``-package text``), surfacing downstream as
``Could not load module Data.Map`` / ``Data.IntMap`` (containers),
STM/Text imports failing to resolve, plus ``should_fail`` CLI stderr
mismatches where the seam refusal (``... unsupported compiler flag
...``, exit 2) stands in for GHC's own CLI banners (``unrecognised
flag``, ``on the commandline: missing argument for flag: -I``,
``Usage: ...``, exit 1; e.g. ``driver:T12625``).

Ownership: ``slot-02``/``slot-03`` own
``run_upstream_runtests.py`` and ``ghc_testsuite_compiler_adapter.py``.
This module never imports or edits the adapter. It is the single
source of truth the ``ghc_testsuite_target_wrapper.py`` seam
(runtime side) consults:

* the pinned boot-package table (``stm``, ``containers``, ``text``)
  complementing the adapter's ``_BLESSED_PACKAGES`` pin, with the
  real exposed modules evidencing resolution (``Data.Map`` /
  ``Data.IntMap`` via ``containers``, ``Control.Concurrent.STM``
  via ``stm``, ``Data.Text`` via ``text``);
* clean staging of those units into the package-db env
  (``stage_package_env`` validates exactly and records the sorted
  colon-joined unit list under ``GHC_JVM_STAGED_PACKAGES``; unknown
  units refuse with GHC's own ``cannot satisfy -package`` wording,
  never a silent drop);
* genuine GHC-matching CLI refusal banners (``unknown_flag_banner``,
  ``missing_arg_banner`` over ``GHC_USAGE_TRAILER``) whose bytes
  match the pinned in-repo GHC ground truth (``frontend/app/Main.hs``
  ``refuseUnknownFlags`` / ``onGhcCommandError``,
  ``tests/foundation/test_frontend_cli_diagnostics_triad.py``,
  ``test_testsuite_fail_bucket_11a_triad.py``: ``unrecognised
  flag: --frobnicate``, ``ghc: on the commandline: missing argument
  for flag: -I``, ``Usage:`` trailer, exit 1);
* ``format_wrapper_refusal`` / ``wrapper_refusal_suffix``: the
  wrapper's ``UNSUPPORTED`` first line stays byte-identical
  (existing triads pin it via ``assertIn``) and a genuine GHC
  ``Usage:`` trailer is appended only for usage-shaped refusals
  (the empty-argv ``usage: ...`` refusal), never for
  transport/JDK/target refusals.

INV-TEST-001/003: no oracle, golden, threshold, or adapter pin is
touched here. Unknown packages/flags keep refusing fail-closed;
only the refusal *wording* on the wrapper seam gains GHC-matching
bytes alongside the unchanged ``UNSUPPORTED`` marker.
"""

from __future__ import annotations

import re

# Note [W254 pinned boot packages]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The three pinned boot packages this slice stages. Exact,
# case-sensitive unit ids (GHC unit ids are case-sensitive:
# ``Stm``, ``stm ``, ``containers-0.8`` are not the pinned units).
# Complements the adapter's ``_BLESSED_PACKAGES``
# (``template-haskell``, ``bytestring``, ``ghc-prim``, ``ghc``,
# ``ghc-bignum``), which this module mirrors by name only and never
# imports: the adapter file is owned by another slot.
PKG_BOOT_UNITS = frozenset({"stm", "containers", "text"})

# Real exposed modules evidencing resolution on the pinned frontend
# tree (the ``Could not load module Data.Map`` / ``Data.IntMap``
# symptom resolves via ``containers``; STM/Text imports via their
# units). Tuples, not lists: the table is a pin, never mutated.
PKG_EXPOSED_MODULES: dict[str, tuple[str, ...]] = {
    "stm": (
        "Control.Concurrent.STM",
        "Control.Concurrent.STM.TVar",
        "Control.Concurrent.STM.TMVar",
        "Control.Concurrent.STM.TChan",
        "Control.Concurrent.STM.TQueue",
        "Control.Monad.STM",
    ),
    "containers": (
        "Data.Map",
        "Data.Map.Strict",
        "Data.Map.Lazy",
        "Data.IntMap",
        "Data.IntMap.Strict",
        "Data.IntMap.Lazy",
        "Data.Set",
        "Data.IntSet",
        "Data.Sequence",
        "Data.Tree",
        "Data.Graph",
    ),
    "text": (
        "Data.Text",
        "Data.Text.Lazy",
        "Data.Text.IO",
        "Data.Text.Encoding",
    ),
}

#: Reverse index: module -> owning pinned unit. Built once; a module
#: naming two pinned units would be a pin error, so the build below
#: refuses duplicates loudly at import time.
MODULE_OWNER: dict[str, str] = {}
for _unit, _mods in PKG_EXPOSED_MODULES.items():
    for _mod in _mods:
        if _mod in MODULE_OWNER:  # pragma: no cover - pin invariant
            raise AssertionError(f"duplicate pinned module {_mod!r}")
        MODULE_OWNER[_mod] = _unit
del _unit, _mods, _mod

#: Env key carrying the staged unit list (sorted, colon-joined, e.g.
#: ``containers:stm``). ``GHC_JVM_TEST_*``-free so neither the
#: adapter's ``compiler_environment`` nor the wrapper's
#: ``child_environment`` strips it; credential/injection deny lists
#: do not match it either, so it flows through both seams intact.
STAGED_PACKAGES_ENV = "GHC_JVM_STAGED_PACKAGES"

#: GHC's own usage trailer (``GHC.Utils.Panic`` ``GhcException``
#: ``Show`` instance for ``UsageError``/``CmdLineError``), pinned
#: against the in-repo ground truth (``.../test_frontend_cli_...``
#: asserts the ``Usage:`` line; ``.../test_testsuite_fail_bucket_...``
#: asserts the missing-argument message plus trailer).
GHC_USAGE_TRAILER = "Usage: For basic information, try the `--help' option."


class PackageRefusal(ValueError):
    """An unstaged package/flag: fail closed, never silently dropped."""


def is_pinned_package(unit: str) -> bool:
    """True exactly for the pinned ``stm``/``containers``/``text`` unit ids.

    Case-sensitive, no whitespace/NUL tolerance: ``Stm``,
    ``stm ``, ``containers-0.8`` are not pinned units.
    """
    return unit in PKG_BOOT_UNITS


def exposed_modules(unit: str) -> tuple[str, ...]:
    """Real exposed modules evidencing ``unit`` resolution.

    Raises :class:`PackageRefusal` with GHC's own ``cannot satisfy``
    wording for anything outside the pin.
    """
    try:
        return PKG_EXPOSED_MODULES[unit]
    except (KeyError, TypeError):
        raise PackageRefusal(f"cannot satisfy -package {unit}") from None


def module_owner(module: str) -> str | None:
    """Owning pinned unit for ``module`` (``Data.Map`` -> ``containers``).

    ``None`` when no pinned unit exposes it: the caller, not this
    table, decides whether that is a hidden-package error or a
    genuine missing module.
    """
    return MODULE_OWNER.get(module)


def _check_unit(unit: object) -> str:
    """Validate one unit id exactly; refuse anything else fail-closed."""
    if not isinstance(unit, str) or not unit:
        raise PackageRefusal(f"cannot satisfy -package {unit!r}")
    if unit != unit.strip() or any(c in unit for c in "\0\r\n \t"):
        raise PackageRefusal(f"cannot satisfy -package {unit!r}")
    if unit not in PKG_BOOT_UNITS:
        raise PackageRefusal(f"cannot satisfy -package {unit}")
    return unit


def package_clauses(unit: str) -> list[str]:
    """GHC ``HasArg`` space-form clauses staging ``unit``: ``[-package, unit]``.

    The pinned frontend validates each exposed unit loudly, exactly
    like the adapter's blessed-unit lane; unknown units refuse with
    GHC's own ``cannot satisfy -package`` wording.
    """
    return ["-package", _check_unit(unit)]


def parse_package_argv(argv: list[str]) -> list[str]:
    """Collect pinned units from ``-package U`` / ``-package=U`` argv words.

    Returns the staged unit list in first-seen order (duplicates
    kept: GHC accepts repeats and the frontend validates each).
    A missing value refuses with GHC's missing-argument wording, an
    unknown value with ``cannot satisfy``; ``-package-db``,
    ``-package-id``, ``-hide-package`` never match the exact
    ``-package`` / ``-package=`` prefix and are left for the caller
    (they refuse on their own lane).
    """
    units: list[str] = []
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == "-package":
            if index + 1 >= len(argv):
                raise PackageRefusal("missing argument for flag: -package")
            units.append(_check_unit(argv[index + 1]))
            index += 2
        elif arg.startswith("-package="):
            units.append(_check_unit(arg[len("-package="):]))
            index += 1
        else:
            index += 1
    return units


def stage_package_env(units: list[str], env: dict[str, str]) -> dict[str, str]:
    """Stage pinned ``units`` cleanly into the package-db env.

    Returns a copy of ``env`` with ``STAGED_PACKAGES_ENV`` set to the
    sorted colon-joined unit list (``containers:stm``); the input is
    never mutated. Every unit is validated exactly (see
    :func:`_check_unit`): unknown units refuse with ``cannot
    satisfy``, so a typo can never stage a silent empty lane. An
    empty unit list returns a copy with the key removed (unstaged).
    """
    staged = dict(env)
    checked = [_check_unit(unit) for unit in units]
    if not checked:
        staged.pop(STAGED_PACKAGES_ENV, None)
        return staged
    staged[STAGED_PACKAGES_ENV] = ":".join(sorted(set(checked)))
    return staged


def unknown_flag_banner(flag: str, prog: str = "ghc",
                        suggestions: tuple[str, ...] = ()) -> str:
    """Genuine GHC ``unrecognised flag`` banner (British spelling).

    First line matches GHC's ``unknownFlagsErr``/``refuseUnknownFlags``
    byte for byte (``ghc: unrecognised flag: --frobnicate`` is
    asserted live in ``test_frontend_cli_diagnostics_triad``); the
    ``Usage:`` trailer matches GHC's ``UsageError`` rendering.
    Suggestions render in GHC's ``did you mean one of:`` shape when
    given (the frontend owns suggestion content from its flag table;
    this renderer never invents it).
    """
    lines = [f"{prog}: unrecognised flag: {flag}"]
    if suggestions:
        lines.append("did you mean one of:")
        lines.extend(f"  {item}" for item in suggestions)
    lines.append(GHC_USAGE_TRAILER)
    return "\n".join(lines)


def missing_arg_banner(flag: str, prog: str = "ghc") -> str:
    """Genuine GHC missing-argument banner (``driver:T12625`` shape).

    ``ghc: on the commandline: missing argument for flag: -I`` plus
    the ``Usage:`` trailer, exit 1 on the GHC side. The
    ``on the commandline`` span is GHC's own call-site span
    (``mkGeneralLocated "on the commandline"`` in both ``ghc`` and
    the pinned frontend).
    """
    return (f"{prog}: on the commandline: missing argument for flag: {flag}\n"
            f"{GHC_USAGE_TRAILER}")


def format_wrapper_refusal(exc: BaseException | str) -> str:
    """The wrapper's ``UNSUPPORTED`` first line, byte-identical.

    Single constructor so the marker can never drift: existing
    triads pin it via ``assertIn("UNSUPPORTED", stderr)``.
    """
    return f"ghc-testsuite-target-wrapper: UNSUPPORTED: {exc}"


def wrapper_refusal_suffix(message: str) -> str | None:
    """Genuine GHC ``Usage:`` trailer for usage-shaped wrapper refusals.

    Returns :data:`GHC_USAGE_TRAILER` exactly when ``message`` is the
    wrapper's own usage refusal (``usage: ghc_testsuite_target_wrapper.py
    TARGET ...``: the empty-argv shape); ``None`` for every
    transport/JDK/target/RTS refusal, whose single ``UNSUPPORTED``
    line stays byte-identical so existing golden pins hold.
    """
    if message.startswith("usage:"):
        return GHC_USAGE_TRAILER
    return None


# Note [W255 stderr/diagnostic passthrough]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Top Pixel ``should_fail`` stderr mismatches cluster on three real-GHC
# diagnostic shapes whose bytes must reach the golden compare
# byte-identical on GHC 9.14:
#
# * ``-Wmissing-home-modules`` warnings (``File.hs:L:C: warning:
#   ... [-Wmissing-home-modules]``, optionally with a ``[GHC-NNNNN]``
#   code): the warning control rides the adapter's pinned warning lane
#   (this module never forwards flags); the stderr shape here is only
#   *classified*, never rewritten;
# * module-resolution errors (``Could not find module`` /
#   ``Could not load module`` / ``Failed to load interface for``):
#   the pinned ``stm``/``containers``/``text`` units above resolve the
#   blessed imports; any other name still fails with GHC's own text;
# * GHC CLI banners (``ghc: unrecognised flag:`` /
#   ``ghc: on the commandline: missing argument for flag:`` plus the
#   ``Usage:`` trailer from :data:`GHC_USAGE_TRAILER`).
#
# The helpers below are pure classifiers plus one identity
# (:func:`passthrough_stderr`): they never strip, rewrite, or weaken
# any normalizer (INV-TEST-001/003). Seam chrome (frontend-failure
# envelope headers, ``supervisor: tool-terminal`` markers,
# ``--- stdout ---`` sections, ``[N of M] Compiling/Linking``
# progress, ``UNSUPPORTED``/``unsupported`` refusal lines) is *not* a
# real diagnostic and classifies ``False`` so it keeps flowing to the
# owning seam's stripper instead of being mistaken for GHC output.

#: Pinned warning tag evidencing a ``-Wmissing-home-modules`` diagnostic.
MISSING_HOME_MODULES_TAG = "[-Wmissing-home-modules]"

#: Exact GHC 9.14 module-resolution sentences (case-sensitive, GHC's
#: own wording; prefixes/suffixes such as ``Can't`` or ``unknown
#: symbol`` are different diagnostics and never match here).
MODULE_RESOLUTION_SENTENCES: tuple[str, ...] = (
    "Could not find module",
    "Could not load module",
    "Failed to load interface for",
)

#: Location-diagnostic shape: ``Path/File.hs:LINE:COL:`` followed by a
#: severity (``error``/``warning``/``info``) or a ``[GHC-NNNNN]`` code
#: (``.lhs`` included; live ``ado002`` rows carry the code with no
#: severity word: ``ado002.hs:8:8: [GHC-83865]``). ``Main.hs: parse
#: error`` without ``:COL`` is a fragment, never a location
#: diagnostic, and stays ``False``.
_GHC_LOCATION_RE = re.compile(
    r"^[^:\r\n]*\.(?:hs|lhs):\d+:\d+: (?:(?:error|warning|info)\b|\[GHC-\d+\])",
    re.MULTILINE,
)

#: GHC CLI banner shape (British spelling only; the American
#: ``unrecognized`` spelling never matches, and the wrapper's
#: lowercase ``usage: ...`` seam refusal never matches).
_GHC_CLI_BANNER_RE = re.compile(
    r"(?:^ghc: (?:unrecognised flag:|on the commandline: "
    r"missing argument for flag:)|^Usage: For basic information)",
    re.MULTILINE,
)


def _as_bytes(data: bytes | str | object) -> bytes | None:
    """Raw stderr bytes for classification, or ``None`` when not classifiable."""
    if isinstance(data, bytes):
        return data
    if isinstance(data, str):
        try:
            return data.encode("utf-8", errors="strict")
        except UnicodeError:
            return None
    return None


def is_missing_home_modules_warning(data: bytes | str) -> bool:
    """True exactly for stderr carrying GHC's ``[-Wmissing-home-modules]`` tag."""
    raw = _as_bytes(data)
    if not raw:
        return False
    return MISSING_HOME_MODULES_TAG.encode("utf-8") in raw


def is_module_resolution_error(data: bytes | str) -> bool:
    """True exactly for stderr carrying a GHC module-resolution sentence."""
    raw = _as_bytes(data)
    if not raw:
        return False
    return any(
        sentence.encode("utf-8") in raw
        for sentence in MODULE_RESOLUTION_SENTENCES
    )


def is_ghc_cli_banner_text(data: bytes | str) -> bool:
    """True exactly for stderr carrying GHC's own CLI banner wording."""
    raw = _as_bytes(data)
    if not raw:
        return False
    return _GHC_CLI_BANNER_RE.search(raw.decode("utf-8", errors="replace")) is not None


def is_ghc_location_diagnostic(data: bytes | str) -> bool:
    """True exactly for stderr carrying a ``File.hs:L:C:`` diagnostic line."""
    raw = _as_bytes(data)
    if not raw:
        return False
    return _GHC_LOCATION_RE.search(raw.decode("utf-8", errors="replace")) is not None


def is_real_ghc_diagnostic(data: bytes | str) -> bool:
    """True when stderr carries a real GHC diagnostic that must pass through.

    Any one of: a ``File.hs:L:C:`` location diagnostic, a
    module-resolution sentence, the ``[-Wmissing-home-modules]`` tag,
    or a GHC CLI banner. Seam chrome (envelope headers, supervisor
    markers, stdout sections, make-progress lines, ``UNSUPPORTED`` /
    ``unsupported`` refusals, empty output) is ``False``.
    """
    raw = _as_bytes(data)
    if not raw:
        return False
    return (
        is_ghc_location_diagnostic(raw)
        or is_module_resolution_error(raw)
        or is_missing_home_modules_warning(raw)
        or is_ghc_cli_banner_text(raw)
    )


def passthrough_stderr(data: bytes) -> bytes:
    """Return compiler stderr byte-identical: real diagnostics are never stripped.

    Identity by contract (INV-TEST-001/003): the owning seams decide
    what to strip; this helper documents that genuine GHC bytes flow
    through untouched. Non-``bytes`` input refuses fail-closed.
    """
    if not isinstance(data, bytes):
        raise TypeError(f"stderr must be bytes, got {type(data).__name__}")
    return data
