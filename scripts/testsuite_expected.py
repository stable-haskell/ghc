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

import re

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


PRE_CMD_FAILED_RAW = "BLOCKED:PRE_CMD_FAILED"
_PRE_CMD_FAILED_RE = re.compile(r"pre[_ ]cmd\s+failed", re.IGNORECASE)


def is_pre_cmd_failed(text):
    """True when *text* names a ``pre_cmd failed`` harness reason.

    Such a test never ran (its setup recipe failed), so it must route
    to BLOCKED, never FAIL/EXPECTED_BROKEN.  Non-strings fail closed.
    Mirrors ``testsuite_pixel_matrix.is_pre_cmd_failed``.
    """
    return isinstance(text, str) and bool(_PRE_CMD_FAILED_RE.search(text))


def precmd_blocked_raw(raw, text):
    """Upgrade a bare ``FAIL`` raw to the pre_cmd BLOCKED raw, else *raw*."""
    if raw == "FAIL" and is_pre_cmd_failed(text):
        return PRE_CMD_FAILED_RAW
    return raw


def normalize_raw_status(raw):
    """Canonicalize a noisy raw status (stderr-flavoured spellings).

    Whitespace/case-folded known tokens map to the accepted ingest
    spellings; ``FAIL:<reason>``-style prefixes keep their reason.
    Unknown text passes through stripped (downstream ``NOT_RUN``);
    non-strings pass through untouched.  Normalization only folds
    spelling -- a FAIL token never becomes PASS/XPASS (INV-TEST-003).
    Mirrors ``testsuite_pixel_matrix.normalize_raw_status``.
    """
    if not isinstance(raw, str):
        return raw
    s = raw.strip()
    low = s.lower().replace(" ", "_")
    known = {"pass": "PASS", "expected_pass": "PASS",
             "fail": "FAIL", "unexpected_failure": "FAIL",
             "fail_expected": "EXPECTED_BROKEN",
             "expected_fail": "EXPECTED_BROKEN",
             "pass_unexpected": "UNEXPECTED_PASS",
             "unexpected_pass": "UNEXPECTED_PASS", "xpass": "UNEXPECTED_PASS",
             "blocked": "BLOCKED", "skipped": "SKIPPED", "way_na": "SKIPPED"}
    if low in known:
        return known[low]
    head, sep, tail = low.partition(":")
    if sep and head in known:
        # ``low`` folds spaces to underscores, so ``FAIL: pre cmd`` arrives
        # as ``fail:_pre_cmd``; strip those separator underscores or the
        # reason gains a spurious leading ``_`` downstream never matches.
        reason = tail.strip().strip("_").split()[0] if tail.strip("_") else ""
        return "%s:%s" % (known[head], reason.upper()) if reason else known[head]
    return s


def _norm_suite(suite):
    """Suite spelling hygiene: ``\\`` -> ``/``, strip ``./``/trailing ``/``,
    collapse ``//`` -- runtests dirs arrive in all of these spellings."""
    s = str(suite or "").replace("\\", "/").strip()
    while s.startswith("./"):
        s = s[2:]
    while "//" in s:
        s = s.replace("//", "/")
    return s.rstrip("/")


def _gates(test):
    """Gate tags, failing closed on malformed shapes.

    A bare string (``"expect_broken"``) would substring-match gate
    checks and a dict would iterate its keys -- both are malformed
    catalog records, so they raise ``ValueError`` (callers fail
    closed to ``unknown``) rather than granting a genuine tag.
    """
    gates = test.get("g")
    if gates is None:
        return []
    if not isinstance(gates, (list, tuple)):
        raise ValueError("malformed gates %r" % (gates,))
    return gates


def expect_broken(test, way):
    """Way-precise structured ``xb`` first, else legacy gate tags.

    Malformed structured entries (wrong arity, ``ways`` not a
    list/tuple -- a bare string would substring-match ways) raise
    ``ValueError`` so callers fail closed to ``unknown``, never to a
    genuine/stale tag.  Tuple entries are way-precise like lists.
    Mirrors ``testsuite_pixel_matrix._expect_broken``.
    """
    if not isinstance(test, dict):
        raise ValueError("unknown test record %r" % (test,))
    xb = test.get("xb")
    if xb:
        if not isinstance(xb, (list, tuple)):
            # A string/dict xb would iterate chars/keys and fall into the
            # bare-ticket branch below, failing open to genuine.
            raise ValueError("malformed xb %r" % (xb,))
        for entry in xb:
            if isinstance(entry, (list, tuple)):
                if len(entry) != 2:
                    raise ValueError("malformed xb entry %r" % (entry,))
                _ticket, ways = entry
                if ways is not None and not isinstance(ways, (list, tuple)):
                    raise ValueError("malformed xb ways %r" % (ways,))
                if not ways or way in ways:
                    return True
            elif entry is None or (isinstance(entry, int)
                                   and not isinstance(entry, bool)):
                # Bare ticket (or ticket-less marker, ``None`` as emitted
                # for digit-less aliases) applies to every way.
                return True
            else:
                raise ValueError("malformed xb entry %r" % (entry,))
        return False
    gates = _gates(test)
    if "expect_broken_for" in gates:
        return True
    return "expect_broken" in gates


def expect_fail_gated(test):
    """Mirror of pixel_matrix ``_expect_fail_gated`` (see its docstring)."""
    if not isinstance(test, dict):
        raise ValueError("unknown test record %r" % (test,))
    gates = _gates(test)
    if "expect_fail" not in gates:
        return False
    if "arch_specific" in gates or "os_specific" in gates:
        return False
    return str(test.get("r") or "") not in RUN_LANE_RUNNERS


def suite_is_file_scoped_req_th(suite):
    suite = _norm_suite(suite)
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
    gates = _gates(test)
    if "expect_fail" in gates:
        return False
    if "req_th" in gates or "req_interp" in gates:
        return True
    return suite_is_file_scoped_req_th(_suite_of(test))


def suite_bucket(test):
    """Top XPASS bucket: ``th`` / ``annotations`` / ``should_fail`` / head.

    Suite spellings are normalized first (``./th``, ``th\\sub``,
    ``th/``); any ``should_fail`` path component buckets to
    ``should_fail`` (``parser/should_fail/sub`` included), with the
    ``th``/``annotations`` heads taking precedence as before.
    """
    suite = _norm_suite(_suite_of(test))
    if suite == "th" or suite.startswith("th/"):
        return "th"
    if suite == "annotations" or suite.startswith("annotations/"):
        return "annotations"
    if "should_fail" in suite.split("/"):
        return "should_fail"
    return suite.split("/", 1)[0] if suite else "unknown"


def xpass_tag(test, way):
    """Tag an XPASS verdict; malformed records (incl. malformed ``xb``)
    fail closed to ``unknown`` (never stale, never genuine, never
    normalized) -- matching the pixel-matrix diagnostic exactly."""
    if not isinstance(test, dict) or not test:
        return "unknown"
    try:
        if expect_broken(test, way):
            return "genuine_expect_broken"
        gates = _gates(test)
        if "expect_fail" in gates:
            return "genuine_expect_fail"
        if stale_req_th_xpass(test, way):
            return "stale_req_th"
    except (ValueError, TypeError, AttributeError):
        return "unknown"
    return "gateless"
