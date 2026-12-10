# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Expectation classification for XPASS dashboard triage (stdlib only).

Pure mirror of the expectation predicates in
``testsuite_pixel_matrix`` (kept local there so that module stays
importable standalone; the w275 triad pins both copies in agreement).
This module owns the *tagging* vocabulary:

* ``genuine_expect_broken`` / ``genuine_expect_fail``: upstream marked
  the test broken/failing and it passed -- genuinely implemented,
  worth upstreaming (INV-TEST-001: never normalized away).
* ``stale_req_th``: the pass rests only on the stale
  ``req_th -> req_interp -> expect='fail'`` funnel on the hermetic
  PureTH lane; ``classify_ingested`` normalizes these to PASS.
* ``gateless``: no expectation gate at all (typical top-bucket
  ``should_fail/`` XPASS) -- a missing-expectation diagnostic that
  still needs audit; never auto-normalized.
* ``unknown``: malformed/non-dict catalog record; fail closed.

Real FAIL verdicts are never reclassified here (INV-TEST-003).
"""

from __future__ import annotations

RUN_LANE_RUNNERS = frozenset({
    "compile_and_run", "multimod_compile_and_run",
    "multi_compile_and_run", "warn_and_run", "run", "compile_run",
    "backpack_run",
})
FILE_SCOPED_REQ_TH_SUITES = frozenset({"th", "th/overloaded"})
AUDITED_REQ_TH_SUITES = frozenset({
    "th/T2014", "th/T20674", "th/should_compile/T13949",
    "th/should_compile/T24081", "th/should_compile/T24870",
    "th/should_compile/T8025",
})


def expect_broken(test, way):
    """Way-precise structured ``xb`` first, else legacy gate tags."""
    if not isinstance(test, dict):
        raise ValueError("unknown test record %r" % (test,))
    xb = test.get("xb")
    if xb:
        for entry in xb:
            if isinstance(entry, (list, tuple)):
                if len(entry) != 2:  # malformed: fail closed as broken
                    return True
                _ticket, ways = entry
                if not ways or way in ways:
                    return True
            else:
                return True
        return False
    gates = test.get("g") or []
    if "expect_broken_for" in gates:
        return True
    return "expect_broken" in gates


def expect_fail_gated(test):
    """Mirror of pixel_matrix ``_expect_fail_gated`` (see its docstring)."""
    if not isinstance(test, dict):
        raise ValueError("unknown test record %r" % (test,))
    gates = test.get("g") or []
    if "expect_fail" not in gates:
        return False
    if "arch_specific" in gates or "os_specific" in gates:
        return False
    return str(test.get("r") or "") not in RUN_LANE_RUNNERS


def suite_is_file_scoped_req_th(suite):
    suite = str(suite or "")
    return (suite in FILE_SCOPED_REQ_TH_SUITES
            or suite in AUDITED_REQ_TH_SUITES
            or suite.startswith("annotations/"))


def _suite_of(test):
    suite = str(test.get("s") or "") if isinstance(test, dict) else ""
    if not suite and isinstance(test, dict):
        suite = str(test.get("id") or "").split(":", 1)[0]
    return suite


def stale_req_th_xpass(test, way):
    """Mirror of pixel_matrix ``_stale_req_th_xpass``."""
    if expect_broken(test, way):
        return False
    gates = test.get("g") or []
    if "expect_fail" in gates:
        return False
    if "req_th" in gates or "req_interp" in gates:
        return True
    return suite_is_file_scoped_req_th(_suite_of(test))


def suite_bucket(test):
    """Top XPASS bucket: ``th`` / ``annotations`` / ``should_fail`` / head."""
    suite = _suite_of(test)
    if suite == "th" or suite.startswith("th/"):
        return "th"
    if suite == "annotations" or suite.startswith("annotations/"):
        return "annotations"
    if suite == "should_fail" or suite.endswith("/should_fail"):
        return "should_fail"
    return suite.split("/", 1)[0] if suite else "unknown"


def xpass_tag(test, way):
    """Tag an XPASS verdict; malformed records fail closed to ``unknown``
    only via the pixel-matrix diagnostic, here malformed ``xb`` counts
    as expect-broken (conservative: never stale, never normalized)."""
    if not isinstance(test, dict) or not test:
        return "unknown"
    try:
        if expect_broken(test, way):
            return "genuine_expect_broken"
        gates = test.get("g") or []
        if "expect_fail" in gates:
            return "genuine_expect_fail"
        if stale_req_th_xpass(test, way):
            return "stale_req_th"
    except (ValueError, TypeError, AttributeError):
        return "unknown"
    return "gateless"
