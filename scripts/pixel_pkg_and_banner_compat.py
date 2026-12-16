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
from collections.abc import Mapping

# Note [W254 pinned boot packages]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The three pinned boot packages this slice stages. Exact,
# case-sensitive unit ids (GHC unit ids are case-sensitive:
# ``Stm``, ``stm ``, ``containers-0.8`` are not the pinned units).
# Complements the adapter's ``_BLESSED_PACKAGES``
# (``template-haskell``, ``bytestring``, ``ghc-prim``, ``ghc``,
# ``ghc-bignum``), which this module mirrors by name only and never
# imports: the adapter file is owned by another slot.
# Note [W259 installed boot units and package renaming suffix]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel follow-up: live upstream rows carry ``-package`` values this
# module refused with ``cannot satisfy`` although the real toolchain
# resolves them:
#
# * the renaming/thinning suffix: ``-package "containers (Data.Map as
#   Map, Data.Set)"``, ``-package "ghc (GHC.Hs.Type as GHC.Hs.MyTypes,
#   GHC.Hs.Utils)"`` (likewise ``ghc (GHC.Types.Unique.FM as
#   Prelude)``). GHC's ``parsePackageFlag`` parses ``pkg_arg [with]
#   [(renamings)]`` where each renaming is ``Mod [as Alias]``,
#   comma-separated. This module mirrors that grammar (see
#   :func:`split_package_value`, an independent mirror of the
#   adapter's own ``_split_package_value`` which this module never
#   imports): the bare unit feeds staging, the suffix never reaches
#   the env. Unbalanced parens, a ``with`` without parens, lowercase
#   module paths, a capitalized ``As``, a missing alias, a trailing
#   comma, or NUL/CR/LF/TAB smuggling refuse fail-closed exactly like
#   an unpinned unit;
# * installed boot units: ``-package ghc-prim`` / ``-package
#   bytestring`` / ``-package template-haskell`` / ``-package ghc``
#   (plus ``ghc-bignum``), mirrored from the adapter's own
#   ``_BLESSED_PACKAGES`` allowlist by name only (see
#   :data:`ADAPTER_BLESSED_UNITS`). They resolve exactly when present
#   in the configured package-db / adapter profile (see the
#   ``installed`` evidence parameter): genuinely missing base units
#   (``boguspkg``, ``base``, ``array``, ...) still refuse with GHC's
#   own ``cannot satisfy`` wording, and the exposed-module table below
#   lists only real boot-library modules (the pinned frontend remains
#   the loud validator of every mentioned module). Nothing is ever
#   fabricated: a unit outside the pinned trio plus the blessed
#   mirror refuses no matter what evidence is offered.
#
# INV-TEST-001/003: no oracle, golden, threshold, or adapter pin is
# touched here. ``is_pinned_package`` keeps its exact trio meaning
# (the adapter's staging filter depends on it); only the refusal
# *wording* on this seam gains GHC-matching bytes alongside the
# unchanged ``UNSUPPORTED`` marker.
PKG_BOOT_UNITS = frozenset({"stm", "containers", "text"})

#: Mirror of the adapter's own ``_BLESSED_PACKAGES`` allowlist, by
#: name only (never imported: the adapter file is owned by another
#: lane). Exactly the boot units the pinned frontend resolves
#: directly on this lane; membership here is the configured compiler
#: adapter profile that :func:`is_resolvable_unit` consults.
ADAPTER_BLESSED_UNITS = frozenset({
    "template-haskell", "bytestring", "ghc-prim", "ghc", "ghc-bignum",
})

#: Env key carrying the configured package-db snapshot: the sorted
#: colon-joined unit list evidencing which blessed boot units are
#: installed (same shape as :data:`STAGED_PACKAGES_ENV`). Callers may
#: pass an env mapping holding this key as the ``installed``
#: evidence to :func:`parse_package_argv` and friends; names outside
#: :data:`ADAPTER_BLESSED_UNITS` are ignored, never honored.
INSTALLED_PACKAGES_ENV = "GHC_JVM_INSTALLED_PACKAGES"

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

#: Real exposed modules evidencing blessed boot-unit resolution.
#: Same contract as :data:`PKG_EXPOSED_MODULES`: only genuine
#: boot-library module names the pinned frontend resolves (it remains
#: the loud validator of every mentioned module). Tuples, never
#: mutated; resolving a blessed unit additionally requires presence
#: evidence (see :func:`is_resolvable_unit`), so this table alone
#: never fabricates an installed unit.
ADAPTER_BLESSED_MODULES: dict[str, tuple[str, ...]] = {
    "ghc-prim": (
        "GHC.Prim",
        "GHC.Types",
        "GHC.CString",
        "GHC.Magic",
        "GHC.Tuple",
    ),
    "bytestring": (
        "Data.ByteString",
        "Data.ByteString.Lazy",
        "Data.ByteString.Char8",
        "Data.ByteString.Short",
    ),
    "template-haskell": (
        "Language.Haskell.TH",
        "Language.Haskell.TH.Syntax",
        "Language.Haskell.TH.Lib",
        "Language.Haskell.TH.Quote",
    ),
    "ghc": (
        "GHC.Hs",
        "GHC.Hs.Type",
        "GHC.Hs.Utils",
        "GHC.Types.Unique.FM",
    ),
    "ghc-bignum": (
        "GHC.Num.BigNat",
        "GHC.Num.Integer",
        "GHC.Num.Natural",
    ),
}

# Note [W262 discoverable boot units]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel P0: genuine GHC boot units ``exceptions`` / ``directory`` /
# ``parsec`` refused on this seam even with package-db evidence,
# although the pinned toolchain resolves them from the boot
# package-db exactly like the adapter-discovered ``array`` (w261).
# They join the evidence-gated discoverable universe (mirrored by
# name from the adapter's ``_DISCOVERABLE_BOOT_PACKAGES`` addition):
# explicit evidence (snapshot mapping or unit iterable) naming one
# resolves it; the ``None`` profile default does not, so they never
# ride unevidenced, and forged evidence for any other unit still
# fabricates nothing. Only genuine boot-library modules are listed
# (the pinned frontend remains the loud validator).
DISCOVERABLE_BOOT_UNITS = frozenset({
    "array", "binary", "deepseq", "mtl", "pretty", "transformers",
    "ghc-boot", "exceptions", "directory", "parsec",
})
DISCOVERABLE_BOOT_MODULES: dict[str, tuple[str, ...]] = {
    "exceptions": (
        "Control.Monad.Catch",
    ),
    "directory": (
        "System.Directory",
    ),
    "parsec": (
        "Text.ParserCombinators.Parsec",
        "Text.ParserCombinators.Parsec.Char",
        "Text.ParserCombinators.Parsec.Combinator",
    ),
}

#: Reverse index: module -> owning pinned or blessed unit. Built
#: once; a module naming two units would be a pin error, so the build
#: below refuses duplicates loudly at import time.
MODULE_OWNER: dict[str, str] = {}
for _unit, _mods in PKG_EXPOSED_MODULES.items():
    for _mod in _mods:
        if _mod in MODULE_OWNER:  # pragma: no cover - pin invariant
            raise AssertionError(f"duplicate pinned module {_mod!r}")
        MODULE_OWNER[_mod] = _unit
for _unit, _mods in ADAPTER_BLESSED_MODULES.items():
    for _mod in _mods:
        if _mod in MODULE_OWNER:  # pragma: no cover - pin invariant
            raise AssertionError(f"duplicate blessed module {_mod!r}")
        MODULE_OWNER[_mod] = _unit
for _unit, _mods in DISCOVERABLE_BOOT_MODULES.items():
    for _mod in _mods:
        if _mod in MODULE_OWNER:  # pragma: no cover - pin invariant
            raise AssertionError(f"duplicate discoverable module {_mod!r}")
        MODULE_OWNER[_mod] = _unit
del _unit, _mods, _mod

#: Env key carrying the staged unit list (sorted, colon-joined, e.g.
#: ``containers:stm``). ``GHC_JVM_TEST_*``-free so neither the
#: adapter's ``compiler_environment`` nor the wrapper's
#: ``child_environment`` strips it; credential/injection deny lists
#: do not match it either, so it flows through both seams intact.
STAGED_PACKAGES_ENV = "GHC_JVM_STAGED_PACKAGES"

# Note [W260 should_fail banner parity]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel temurin-jar ``junit.xml``: ``44x`` should_fail rows carry the
# frontend's own usage banner (``unknown or incomplete flag: -g3`` +
# lowercase ``usage: ...`` ending ``forwards to the real frontend
# with the other compiler flags.``), plus ``-Wfoobar`` (``[GHC-93741]``
# unrecognised-warning-flag), ``-trust`` / ``-fpackage-trust``
# (``[GHC-83552] -fpackage-trust ignored``) and ``-package pkg (Mod
# as Alias)`` rows. The genuine ``on the commandline:`` GHC
# diagnostics and the ``Can't parse package flag:`` refusal classify
# as real diagnostics (byte-identical passthrough); the frontend
# usage banner is seam chrome -- named by
# :data:`FRONTEND_USAGE_MARKER`, never a real diagnostic, earning
# only the GHC ``Usage:`` trailer on the wrapper seam. Alias
# bindings are exposed for classification; the frontend keeps the
# genuine ambiguity/parse verdicts (package09e, prime aliases).

#: GHC's own usage trailer (``GHC.Utils.Panic`` ``GhcException``
#: ``Show`` instance for ``UsageError``/``CmdLineError``), pinned
#: against the in-repo ground truth (``.../test_frontend_cli_...``
#: asserts the ``Usage:`` line; ``.../test_testsuite_fail_bucket_...``
#: asserts the missing-argument message plus trailer).
#:
#: Note [W259 banner audit]: the pixel follow-up cited ~44
#: ``should_fail`` stderr rows ending in ``forwards to the real
#: frontend with the other compiler flags.``. That sentence matches
#: no string owned by this module nor any ``scripts/`` seam text, so
#: the audit tightens nothing here: both banners stay byte-identical
#: to the pinned GHC ground truth, locked by the adapter-parity
#: assertions in
#: ``test_pixel_w259_pkg_rename_and_banner_triad.py`` (the adapter's
#: live ``GhcCliError`` texts equal these renderers exactly, exit 1
#: with no adapter prefix).
GHC_USAGE_TRAILER = "Usage: For basic information, try the `--help' option."


class PackageRefusal(ValueError):
    """An unstaged package/flag: fail closed, never silently dropped."""


def single_line_refusal(exc: BaseException) -> str:
    """One-line rendering of a refusal (never a multi-line traceback).

    Collapses every whitespace/NUL run in ``str(exc)`` to a single
    space, so a refusal naming a renaming value (or smuggling a
    newline) still renders as exactly one stderr line on the
    adapter seam. An empty message falls back to GHC's own
    ``cannot satisfy -package`` wording instead of a blank line.
    """
    text = " ".join(str(exc).replace("\0", " ").split())
    return text or "cannot satisfy -package"


def is_pinned_package(unit: str) -> bool:
    """True exactly for the pinned ``stm``/``containers``/``text`` unit ids.

    Case-sensitive, no whitespace/NUL tolerance: ``Stm``,
    ``stm ``, ``containers-0.8`` are not pinned units. Unchanged by
    w259: the adapter's staging filter depends on this exact trio.
    """
    return unit in PKG_BOOT_UNITS


def is_blessed_boot_unit(unit: str) -> bool:
    """True exactly for the adapter-profile blessed boot units.

    Membership in :data:`ADAPTER_BLESSED_UNITS` (``template-haskell``,
    ``bytestring``, ``ghc-prim``, ``ghc``, ``ghc-bignum``), mirrored
    by name only from the adapter's own allowlist. Case-sensitive,
    no whitespace tolerance; a renaming suffix is not a unit id and
    never matches here (see :func:`split_package_value`).
    """
    return unit in ADAPTER_BLESSED_UNITS


def _evidence_units(installed: object) -> frozenset[str]:
    """Normalize ``installed`` presence evidence to a blessed subset.

    * ``None``: the configured compiler adapter profile itself, i.e.
      the full :data:`ADAPTER_BLESSED_UNITS` mirror (the profile
      under which live pixel rows evidence these units installed);
    * a :class:`~collections.abc.Mapping`: an env snapshot holding
      the colon-joined :data:`INSTALLED_PACKAGES_ENV` list;
    * any other iterable: explicit unit ids (a single string counts
      as one unit, never as characters).
    Names outside the blessed mirror plus the w262 discoverable
    boot universe are dropped, never honored, so evidence can
    widen acceptance only to genuine boot units -- never fabricate
    one. The ``None`` profile default stays blessed-only.
    """
    if installed is None:
        return frozenset(ADAPTER_BLESSED_UNITS)
    if isinstance(installed, Mapping):
        raw = installed.get(INSTALLED_PACKAGES_ENV, "")
        items = raw.split(":") if isinstance(raw, str) else []
    elif isinstance(installed, str):
        items = [installed]
    else:
        try:
            items = list(installed)  # type: ignore[arg-type]
        except TypeError:
            raise PackageRefusal(
                f"cannot satisfy -package {installed!r}") from None
        items = [u for u in items if isinstance(u, str)]
    return frozenset(u for u in items
                     if u in ADAPTER_BLESSED_UNITS
                     or u in DISCOVERABLE_BOOT_UNITS)


def is_resolvable_unit(unit: object, installed: object = None) -> bool:
    """True exactly when ``unit`` (bare id or full renaming value) resolves.

    The pinned trio always resolves; a blessed boot unit resolves
    exactly when present in the ``installed`` evidence (see
    :func:`_evidence_units`). Anything else -- genuinely missing
    base units, malformed values, non-strings -- is ``False``, never
    an exception: callers needing GHC's wording use
    :func:`exposed_modules` / :func:`parse_package_argv`.
    """
    try:
        base, _tail = split_package_value(unit)
    except PackageRefusal:
        return False
    if base in PKG_BOOT_UNITS:
        return True
    return base in _evidence_units(installed)


# Note [W259 package renaming suffix grammar]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Independent mirror of the adapter's own ``_split_package_value``
# (which this module never imports): GHC's ``parsePackageFlag``
# parses ``pkg_arg [with] [(renamings)]`` where each renaming is
# ``Mod [as Alias]``, comma-separated. The bare unit is the leading
# space/paren-free run (``match``, never ``fullmatch``); the suffix
# is grammar, never a per-test module list: dotted uppercase-led
# module paths (every component uppercase-led, exactly like Haskell
# source, trailing ``'`` primes admitted like the sibling ``-unit``
# / ``-main-is`` lanes), the exact lowercase ``as`` keyword, the
# exact lowercase ``with`` keyword, single ASCII spaces (a shell word
# can only carry other whitespace via quoting, which refuses
# fail-closed like every other value lane), comma separators with no
# trailing comma, and balanced parens. The pinned frontend validates
# every mentioned module loudly (unknown modules fail there, never
# here). Malformed suffixes (unbalanced parens, ``with`` without
# parens, lowercase module paths, ``As`` / missing alias, trailing
# commas, empty units, NUL/newline/TAB smuggling) refuse exactly
# like an unpinned unit.
_PACKAGE_UNIT_PREFIX_RE = re.compile(r"[^ ()]+")
#: One dotted uppercase-led module path (``GHC.Hs.Type``, ``Data.Map``).
_PACKAGE_MOD = r"[A-Z][A-Za-z0-9_']*(\.[A-Z][A-Za-z0-9_']*)*"
#: One renaming item: ``Mod`` or ``Mod as Alias`` (exact lowercase ``as``).
_PACKAGE_ITEM = _PACKAGE_MOD + "( +as +" + _PACKAGE_MOD + ")?"
#: The optional renaming suffix (``fullmatch``ed against the value tail).
_PACKAGE_SUFFIX_RE = re.compile(
    r" *(with *)?\( *(" + _PACKAGE_ITEM + r"( *, *" + _PACKAGE_ITEM
    + r")*)? *\)")


def split_package_value(value: object) -> tuple[str, str]:
    """Split one ``-package`` value into ``(bare_unit, suffix)``.

    ``containers (Data.Map as Map, Data.Set)`` splits to
    ``("containers", " (Data.Map as Map, Data.Set)")``; a bare
    ``ghc-prim`` splits to ``("ghc-prim", "")``. Malformed values
    (empty, non-string, NUL/CR/LF/TAB smuggling, leading
    space/paren, unbalanced parens, ``with`` without parens, or any
    other suffix-grammar violation) refuse fail-closed with GHC's
    own ``cannot satisfy -package`` wording. The base unit's
    *presence* is decided by the caller (:func:`is_resolvable_unit`,
    :func:`exposed_modules`, ...), never here.
    """
    if not isinstance(value, str) or not value \
            or any(c in value for c in "\0\r\n\t"):
        raise PackageRefusal(f"cannot satisfy -package {value!r}")
    prefix = _PACKAGE_UNIT_PREFIX_RE.match(value)
    if prefix is None:
        raise PackageRefusal(f"cannot satisfy -package {value!r}")
    head, tail = prefix.group(0), value[prefix.end():]
    if tail and _PACKAGE_SUFFIX_RE.fullmatch(tail) is None:
        raise PackageRefusal(f"cannot satisfy -package {value!r}")
    return head, tail


#: One renaming item inside the suffix (grammar mirrors
#: :data:`_PACKAGE_ITEM`; the base is captured for binding extraction).
_PACKAGE_BINDING_ITEM_RE = re.compile(
    r"([A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*)"
    r"(?: +as +([A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*))?")


def package_alias_bindings(value: object) -> tuple[tuple[str, str], ...]:
    """Validated ``(module, alias)`` bindings of one ``-package`` value.

    ``containers (Data.Map as Map, Data.Set)`` binds
    ``(("Data.Map", "Map"), ("Data.Set", "Data.Set"))`` -- a thinning
    item binds its module to itself. Bare units and empty renaming
    lists bind nothing. The value is validated exactly like
    :func:`parse_package_argv` under the default adapter profile
    (malformed suffixes and unresolvable base units alike refuse
    with ``cannot satisfy``). Duplicate aliases are *reported* by
    :func:`duplicate_package_aliases`, never refused here: the
    pinned frontend owns the genuine ambiguity verdict and its
    wording (``package09e``: ``Ambiguous module name 'M'``).
    """
    head, tail = split_package_value(value)
    if not is_resolvable_unit(head):
        raise PackageRefusal(f"cannot satisfy -package {value}")
    if not tail:
        return ()
    inner = tail[tail.index("(") + 1:tail.rindex(")")]
    bindings: list[tuple[str, str]] = []
    for item in inner.split(","):
        item = item.strip(" ")
        if not item:
            continue
        match = _PACKAGE_BINDING_ITEM_RE.fullmatch(item)
        if match is None:  # pragma: no cover - suffix already validated
            raise PackageRefusal(f"cannot satisfy -package {value!r}")
        module = match.group(1)
        bindings.append((module, match.group(2) or module))
    return tuple(bindings)


def duplicate_package_aliases(value: object) -> tuple[str, ...]:
    """Sorted aliases bound more than once by one ``-package`` value.

    Classification only (see :func:`package_alias_bindings`): a
    duplicate alias is a genuine frontend error, never a silent
    staging success and never a ``cannot satisfy`` refusal invented
    on this seam.
    """
    seen: set[str] = set()
    duplicates: set[str] = set()
    for _module, alias in package_alias_bindings(value):
        if alias in seen:
            duplicates.add(alias)
        seen.add(alias)
    return tuple(sorted(duplicates))


def _check_value(value: object, evidence: frozenset[str]) -> str:
    """Validate one ``-package`` value; return its bare unit.

    Splits the renaming suffix (see :func:`split_package_value`),
    then gates the base unit: the pinned trio always rides, a
    blessed boot unit rides exactly when present in ``evidence``.
    Anything else refuses with GHC's own ``cannot satisfy -package``
    wording naming the full offending value, so a typo or a
    genuinely missing unit can never stage a silent lane.
    """
    if isinstance(value, str) and value:
        head, _tail = split_package_value(value)
        if head in PKG_BOOT_UNITS or head in evidence:
            return head
        raise PackageRefusal(f"cannot satisfy -package {value}")
    if isinstance(value, str):
        raise PackageRefusal(f"cannot satisfy -package {value!r}")
    raise PackageRefusal(f"cannot satisfy -package {value!r}")


def exposed_modules(unit: str, installed: object = None) -> tuple[str, ...]:
    """Real exposed modules evidencing ``unit`` resolution.

    Accepts a bare unit id or a full renaming value (the suffix is
    split and ignored: staging records units, never modules). The
    pinned trio always resolves; a blessed boot unit resolves
    exactly when present in the ``installed`` evidence (see
    :func:`_evidence_units`). Raises :class:`PackageRefusal` with
    GHC's own ``cannot satisfy`` wording for anything else -- no
    module list is ever invented for a unit outside the pin plus the
    blessed mirror.
    """
    try:
        head, _tail = split_package_value(unit)
    except PackageRefusal:
        raise PackageRefusal(f"cannot satisfy -package {unit}") from None
    if head in PKG_EXPOSED_MODULES:
        return PKG_EXPOSED_MODULES[head]
    if head in ADAPTER_BLESSED_MODULES \
            and head in _evidence_units(installed):
        return ADAPTER_BLESSED_MODULES[head]
    if head in DISCOVERABLE_BOOT_MODULES \
            and head in _evidence_units(installed):
        return DISCOVERABLE_BOOT_MODULES[head]
    raise PackageRefusal(f"cannot satisfy -package {unit}") from None


def module_owner(module: str) -> str | None:
    """Owning pinned or blessed unit for ``module``.

    ``Data.Map`` -> ``containers``, ``GHC.Hs.Type`` -> ``ghc``.
    ``None`` when no resolvable unit exposes it: the caller, not
    this table, decides whether that is a hidden-package error or a
    genuine missing module.
    """
    return MODULE_OWNER.get(module)


def package_clauses(unit: str, installed: object = None) -> list[str]:
    """GHC ``HasArg`` space-form clauses staging ``unit``: ``[-package, unit]``.

    Accepts a bare unit id or a full renaming value, forwarded
    verbatim (exactly like the adapter's blessed-unit lane, which
    rides the whole shell word so the real frontend parses the
    suffix). The pinned frontend validates each exposed unit loudly;
    unknown units refuse with GHC's own ``cannot satisfy -package``
    wording.
    """
    _check_value(unit, _evidence_units(installed))
    return ["-package", unit]


def parse_package_argv(argv: list[str],
                       installed: object = None) -> list[str]:
    """Collect bare units from ``-package U`` / ``-package=U`` argv words.

    Returns the staged unit list in first-seen order (duplicates
    kept: GHC accepts repeats and the frontend validates each).
    Renaming values contribute their bare unit (``containers (Data.Map
    as Map, Data.Set)`` -> ``containers``). The pinned trio always
    rides; a blessed boot unit rides exactly when present in the
    ``installed`` evidence (``None``: the configured adapter profile;
    a mapping: the :data:`INSTALLED_PACKAGES_ENV` snapshot; an
    iterable: explicit unit ids). A missing value refuses with GHC's
    missing-argument wording, an unknown value or a malformed suffix
    with ``cannot satisfy``; ``-package-db``, ``-package-id``,
    ``-hide-package`` never match the exact ``-package`` /
    ``-package=`` prefix and are left for the caller (they refuse on
    their own lane).
    """
    evidence = _evidence_units(installed)
    units: list[str] = []
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == "-package":
            if index + 1 >= len(argv):
                raise PackageRefusal("missing argument for flag: -package")
            units.append(_check_value(argv[index + 1], evidence))
            index += 2
        elif arg.startswith("-package="):
            units.append(_check_value(arg[len("-package="):], evidence))
            index += 1
        else:
            index += 1
    return units


def stage_package_env(units: list[str], env: dict[str, str],
                      installed: object = None) -> dict[str, str]:
    """Stage resolvable ``units`` cleanly into the package-db env.

    Returns a copy of ``env`` with ``STAGED_PACKAGES_ENV`` set to the
    sorted colon-joined bare unit list (``containers:stm``);
    renaming values contribute their bare unit, the suffix never
    reaching the env. The input is never mutated. Every unit is
    validated exactly (see :func:`_check_value`): unknown units
    refuse with ``cannot satisfy``, so a typo can never stage a
    silent empty lane. An empty unit list returns a copy with the key
    removed (unstaged).
    """
    evidence = _evidence_units(installed)
    staged = dict(env)
    checked = [_check_value(unit, evidence) for unit in units]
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


def _osa_distance(a: str, b: str) -> int:
    """Restricted Damerau-Levenshtein (optimal string alignment) distance.

    Mirrors GHC ``restrictedDamerauLevenshteinDistance`` (``Utils/Misc``):
    insertions, deletions, substitutions, and one adjacent transposition
    per substring, each at cost 1.
    """
    la, lb = len(a), len(b)
    row_prev2: list[int] | None = None
    row_prev = list(range(lb + 1))
    for i in range(1, la + 1):
        row = [i] + [0] * lb
        for j in range(1, lb + 1):
            cost = 0 if a[i - 1] == b[j - 1] else 1
            row[j] = min(row_prev[j] + 1, row[j - 1] + 1,
                         row_prev[j - 1] + cost)
            if (row_prev2 is not None and j > 1
                    and a[i - 1] == b[j - 2] and a[i - 2] == b[j - 1]):
                row[j] = min(row[j], row_prev2[j - 2] + 1)
        row_prev2, row_prev = row_prev, row
    return row_prev[lb]


def _fuzzy_match(key: str, candidates) -> list[str]:
    """GHC ``fuzzyLookup``: distance <= (len+2)//4, ranked, at most 3."""
    threshold = (len(key) + 2) // 4
    ranked = sorted(
        (_osa_distance(cand, key), len(cand), cand)
        for cand in candidates
        if _osa_distance(cand, key) <= threshold)
    return [cand for _dist, _len, cand in ranked[:3]]


def flag_suggestions(flag: str, candidates) -> list[str]:
    """GHC ``flagSuggestions`` mirror (``Driver/Session`` #11789).

    With ``=`` in ``flag``, the whole token fuzzy-matches only the
    candidates carrying ``=`` and the name before ``=`` matches the
    rest; without ``=`` the whole token matches every candidate.
    ``candidates`` is the caller's known-spelling universe: this
    renderer invents nothing beyond GHC's own ranking rule.
    """
    pool = list(candidates)
    if "=" in flag:
        name = flag.split("=", 1)[0]
        return (_fuzzy_match(flag, [c for c in pool if "=" in c])
                + _fuzzy_match(name, [c for c in pool if "=" not in c]))
    return _fuzzy_match(flag, pool)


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


def jobs_syntax_banner(prog: str = "ghc") -> str:
    """Pinned GHC's OptIntSuffix diagnostic for nonpositive job counts."""
    return (f"{prog}: on the commandline: Syntax: -j[n] where n > 0\n"
            f"{GHC_USAGE_TRAILER}")


def main_is_banner(value: str, prog: str = "ghc") -> str:
    """GHC's setMainIs prints the rejected value verbatim, including quotes."""
    return (f"{prog}: on the commandline: Can't parse -main-is "
            f"\"{value}\" as an identifier or module.\n"
            f"{GHC_USAGE_TRAILER}")


#: Safe Haskell trust value flags (``HasArg`` in GHC's ``Session.hs``):
#: a bare trailing ``-trust``/``-distrust`` is GHC's missing-argument
#: shape (see :func:`missing_arg_banner`); ``-fpackage-trust`` ignored
#: without a Safe Haskell flag is the ``[GHC-83552]`` command-line
#: warning classified by :func:`is_commandline_diagnostic_text`.
TRUST_FLAG_NAMES: tuple[str, ...] = ("-trust", "-distrust")


def unrecognised_warning_flag_banner(flag: str, *,
                                     error: bool = False) -> str:
    """Genuine GHC ``[GHC-93741]`` unrecognised-warning-flag banner.

    Warning shape (``driver:T11429a``, exit 0):
    ``on the commandline: warning: [GHC-93741]
    [-Wunrecognised-warning-flags]`` + indented body. Error shape
    (``T11429c`` plus ``-Werror``, exit 1): ``error:`` severity and
    the ``Werror=unrecognised-warning-flags`` group tag. Sibling
    command-line diagnostics (``[GHC-83552] -fpackage-trust
    ignored``) share the ``on the commandline:`` location but are
    never rendered here. ``flag`` must be one ``-W<name>`` word (no
    whitespace/NUL/CR/LF, nonempty name): anything else raises
    :class:`ValueError` -- this renderer never invents a banner for
    a flag GHC would call something else.
    """
    if not isinstance(flag, str) or not flag.startswith("-W") \
            or len(flag) <= 2 or any(c in flag for c in " \0\r\n\t"):
        raise ValueError(f"not a -W warning flag: {flag!r}")
    if error:
        head = ("on the commandline: error: [GHC-93741] "
                "[-Wunrecognised-warning-flags, "
                "Werror=unrecognised-warning-flags]")
    else:
        head = ("on the commandline: warning: [GHC-93741] "
                "[-Wunrecognised-warning-flags]")
    return f"{head}\n    unrecognised warning flag: {flag}"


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
    TARGET ...``: the empty-argv shape) or the frontend's usage
    banner (:func:`is_frontend_usage_banner`: ``unknown or incomplete
    flag: ...`` + lowercase ``usage:`` + :data:`FRONTEND_USAGE_MARKER`,
    the w260 ``44x`` should_fail shape); ``None`` for every
    transport/JDK/target/RTS refusal, whose single ``UNSUPPORTED``
    line stays byte-identical so existing golden pins hold. Partial
    usage shapes (any leg missing) earn no trailer.
    """
    if message.startswith("usage:"):
        return GHC_USAGE_TRAILER
    if is_frontend_usage_banner(message):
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
# ``--- stdout ---`` sections, ``[N of M] Compiling/Linking/Processing``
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


#: Command-line-located GHC diagnostic head: ``on the commandline:``
#: optionally carrying a ``warning:``/``error:`` severity word (the
#: junit-normalised golden strips it), then a ``[GHC-NNNNN]`` code.
_COMMANDLINE_DIAGNOSTIC_RE = re.compile(
    r"^on the commandline: (?:(?:warning|error): )?\[GHC-\d+\]",
    re.MULTILINE,
)

#: ``[GHC-93741]`` unrecognised-warning-flag head (either severity
#: shape, or the severity-less normalised shape) plus its exact body.
_UNRECOGNISED_WARNING_FLAG_RE = re.compile(
    r"^on the commandline: (?:(?:warning|error): )?\[GHC-93741\] "
    r"\[-Wunrecognised-warning-flags(?:, Werror=unrecognised-warning-flags)?\]\r?\n"
    r"    unrecognised warning flag: -W\S+",
    re.MULTILINE,
)

#: ``[GHC-83552]`` package-trust-ignored head plus its exact body
#: (``-fpackage-trust ignored; must be specified with a Safe Haskell
#: flag`` -- the bare ``-trust`` missing-argument shape is the CLI
#: banner lane, never this warning).
_PACKAGE_TRUST_IGNORED_RE = re.compile(
    r"^on the commandline: (?:(?:warning|error): )?\[GHC-83552\]\r?\n"
    r"    -fpackage-trust ignored; must be specified with a Safe "
    r"Haskell flag",
    re.MULTILINE,
)

#: GHC's unparseable ``-package`` value refusal (``<command line>:
#: Can't parse package flag: <value>``, exit 1).
_PACKAGE_FLAG_PARSE_ERROR_RE = re.compile(
    r"^<command line>: Can't parse package flag: \S",
    re.MULTILINE,
)

#: The frontend's own usage-banner tail sentence (seam chrome owned
#: by the frontend CLI, never GHC diagnostic bytes).
FRONTEND_USAGE_MARKER = (
    "forwards to the real frontend with the other compiler flags.")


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


def _decoded(data: bytes | str) -> str | None:
    raw = _as_bytes(data)
    if not raw:
        return None
    return raw.decode("utf-8", errors="replace")


def is_commandline_diagnostic_text(data: bytes | str) -> bool:
    """True exactly for an ``on the commandline: [GHC-NNNNN]`` head line.

    Shape only (severity word optional -- the normalised golden
    strips it): the ``[GHC-93741]``/``[GHC-83552]`` specifics below
    additionally pin their exact bodies before
    :func:`is_real_ghc_diagnostic` trusts the text.
    """
    text = _decoded(data)
    return text is not None and _COMMANDLINE_DIAGNOSTIC_RE.search(text) is not None


def is_unrecognised_warning_flag_text(data: bytes | str) -> bool:
    """True exactly for the ``[GHC-93741]`` unrecognised-warning-flag pair.

    Head (either severity shape or the severity-less normalised
    shape) *and* the exact ``unrecognised warning flag: -W<name>``
    body -- either leg alone, or the American ``unrecognized``
    spelling, never matches.
    """
    text = _decoded(data)
    return text is not None \
        and _UNRECOGNISED_WARNING_FLAG_RE.search(text) is not None


def is_package_flag_parse_error_text(data: bytes | str) -> bool:
    """True exactly for ``<command line>: Can't parse package flag: <value>``."""
    text = _decoded(data)
    return text is not None \
        and _PACKAGE_FLAG_PARSE_ERROR_RE.search(text) is not None


def is_frontend_usage_banner(data: bytes | str) -> bool:
    """True exactly for the frontend CLI's own usage banner (seam chrome).

    All three legs required: an ``unknown or incomplete flag:`` first
    line, a lowercase ``usage:`` line (GHC's trailer is capitalised
    ``Usage: For basic information`` and never matches), and
    :data:`FRONTEND_USAGE_MARKER`. Any leg missing is a partial text
    and classifies ``False`` -- fail closed, never chrome by guess.
    """
    text = _decoded(data)
    if text is None:
        return False
    lines = text.splitlines()
    if not lines or not lines[0].startswith("unknown or incomplete flag:"):
        return False
    if FRONTEND_USAGE_MARKER not in text:
        return False
    return any(line.startswith("usage:") for line in lines[1:])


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
    a GHC CLI banner, a ``[GHC-93741]`` unrecognised-warning-flag
    pair, a ``[GHC-83552]`` package-trust-ignored pair, or a
    ``Can't parse package flag:`` refusal. The frontend usage
    banner is seam chrome and is ``False`` even when its body
    carries usage wording (checked first, fail closed). Seam chrome
    (envelope headers, supervisor markers, stdout sections,
    make-progress lines, ``UNSUPPORTED`` / ``unsupported``
    refusals, empty output) is ``False``.
    """
    raw = _as_bytes(data)
    if not raw:
        return False
    if is_frontend_usage_banner(raw):
        return False
    text = raw.decode("utf-8", errors="replace")
    return (
        is_ghc_location_diagnostic(raw)
        or is_module_resolution_error(raw)
        or is_missing_home_modules_warning(raw)
        or is_ghc_cli_banner_text(raw)
        or _UNRECOGNISED_WARNING_FLAG_RE.search(text) is not None
        or _PACKAGE_TRUST_IGNORED_RE.search(text) is not None
        or _PACKAGE_FLAG_PARSE_ERROR_RE.search(text) is not None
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
