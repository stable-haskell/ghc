# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Executable model of the upstream ``req_th`` / ``have_th`` gate separation.

Mirrors the semantics of
``patches/ghc-9.14/0001-testsuite-req_th-use_have_th-distinct-from-have_interp.patch``
(``testsuite/driver/testlib.py`` + ``testsuite/driver/testglobals.py`` on the
``ghc-9.14`` branch) so lane tooling and tests can reason about gate impact
without executing the upstream driver:

* :func:`resolve_have_th` -- the ``have_th()`` resolution: an explicit
  ``config.have_th`` wins, otherwise TH rides on the interpreter except on
  the JavaScript backend (the historical ``js_arch()`` carve-out).
* :func:`req_th_disposition` -- the patched ``req_th`` outcome
  (``expect='fail'`` vs run, plus the unchanged ``ghc_dynamic()`` way omit).
* :func:`req_interp_disposition` -- the *unchanged* ``req_interp`` outcome
  for genuinely interpreter-only tests.
* :func:`classify_verdict` -- how ``(expect, raw outcome)`` maps to the
  lane verdict (``PASS``/``FAIL``/``XPASS``/``XFAIL``).
* :func:`report_gate_impact` -- exact per-test old-vs-new gate impact.

INV-TEST-001/003 compliance: this module is analysis-only. It never rewrites
``.T`` expectations, never reclassifies ingested lane verdicts, and never
promotes a failing test to passing: :func:`report_gate_impact` records both
dispositions for every moved test and fail-closes (raises
:exc:`GateRefused`) on any input that would hide a failure, including a
moved test whose raw outcome is not a pass.
"""

from __future__ import annotations

import argparse
import json
import sys
from typing import Any, Dict, List, Optional, Tuple


class GateRefused(ValueError):
    """Raised when a gate input would be ambiguous or would hide a failure."""


OMITTED_DYNAMIC_WAYS: Tuple[str, ...] = ("profasm", "profthreaded")

_VALID_RAW = frozenset({"pass", "fail"})


def _need_bool(name: str, value: Any) -> bool:
    # Strict: ``bool`` only. ``isinstance(True, int)`` is True, so check the
    # exact type -- a truthy string or ``0``/``1`` must fail closed rather
    # than silently coerce.
    if type(value) is not bool:
        raise GateRefused(
            "%s must be a bool, got %r (%s)" % (name, value, type(value).__name__)
        )
    return value


def _need_opt_bool(name: str, value: Any) -> Optional[bool]:
    if value is not None and type(value) is not bool:
        raise GateRefused(
            "%s must be None/True/False, got %r (%s)"
            % (name, value, type(value).__name__)
        )
    return value


def resolve_have_th(
    have_th: Optional[bool], have_interp: bool, is_js_arch: bool
) -> bool:
    """Resolve whether TH splices can run (mirrors patched ``have_th()``)."""
    have_th = _need_opt_bool("have_th", have_th)
    have_interp = _need_bool("have_interp", have_interp)
    is_js_arch = _need_bool("is_js_arch", is_js_arch)
    if have_th is not None:
        return have_th
    # Historical default: TH rides on the interpreter, except on JS.
    return have_interp or is_js_arch


def req_th_disposition(
    have_th: Optional[bool],
    have_interp: bool,
    is_js_arch: bool,
    ghc_dynamic: bool = False,
) -> Dict[str, Any]:
    """Outcome of patched ``req_th``: ``{"expect_fail": bool, "omit": [...]}``.

    ``omit`` lists ways removed by the unchanged ``ghc_dynamic()`` arm; the
    JS early-return (run, no omit) is preserved exactly.
    """
    ghc_dynamic = _need_bool("ghc_dynamic", ghc_dynamic)
    resolved = resolve_have_th(have_th, have_interp, is_js_arch)
    if resolved and is_js_arch:
        return {"expect_fail": False, "omit": []}
    return {
        "expect_fail": not resolved,
        "omit": list(OMITTED_DYNAMIC_WAYS) if ghc_dynamic else [],
    }


def req_interp_disposition(have_interp: bool) -> Dict[str, Any]:
    """Outcome of the *unchanged* ``req_interp`` (genuinely interp-only)."""
    have_interp = _need_bool("have_interp", have_interp)
    return {"expect_fail": not have_interp}


def legacy_req_th_disposition(
    have_interp: bool, is_js_arch: bool, ghc_dynamic: bool = False
) -> Dict[str, Any]:
    """Outcome of the pre-patch ``req_th`` (``js_arch`` carve-out + funnel)."""
    have_interp = _need_bool("have_interp", have_interp)
    is_js_arch = _need_bool("is_js_arch", is_js_arch)
    ghc_dynamic = _need_bool("ghc_dynamic", ghc_dynamic)
    if is_js_arch:
        return {"expect_fail": False, "omit": []}
    return {
        "expect_fail": not have_interp,
        "omit": list(OMITTED_DYNAMIC_WAYS) if ghc_dynamic else [],
    }


def classify_verdict(expect_fail: bool, raw: str) -> str:
    """Map ``(expect_fail, raw pass/fail)`` to the lane verdict."""
    expect_fail = _need_bool("expect_fail", expect_fail)
    if raw not in _VALID_RAW:
        raise GateRefused("raw outcome must be 'pass' or 'fail', got %r" % (raw,))
    if expect_fail:
        return "XFAIL" if raw == "fail" else "XPASS"
    return "PASS" if raw == "pass" else "FAIL"


def _case_gates(case: Dict[str, Any]) -> List[str]:
    gates = case.get("gates", [])
    if not isinstance(gates, list) or any(type(g) is not str for g in gates):
        raise GateRefused("case %r has a malformed 'gates' list" % (case.get("id"),))
    for g in gates:
        if g not in ("req_th", "req_interp"):
            raise GateRefused(
                "case %r names unknown gate %r" % (case.get("id"), g)
            )
    return gates


def report_gate_impact(
    cases: List[Dict[str, Any]],
    have_th: Optional[bool],
    have_interp: bool,
    is_js_arch: bool = False,
    ghc_dynamic: bool = False,
) -> Dict[str, Any]:
    """Report the exact old-vs-new gate impact for a list of test cases.

    Each case is ``{"id": str, "gates": [...], "raw": "pass"|"fail"|None}``.
    ``raw`` may be ``None`` when only gate movement (not verdicts) is analyzed.

    Fail-closed arms (INV-TEST-001/003):

    * a test moving ``expect_fail -> run`` whose ``raw`` is ``"fail"`` is
      reported under ``promotions_blocked`` and the whole report raises
      :exc:`GateRefused` -- a failure is never silently promoted to PASS;
    * ``req_interp``-only tests must never move; any movement raises;
    * every moved test keeps its old disposition in the report, so no
      expectation is erased.
    """
    have_th = _need_opt_bool("have_th", have_th)
    have_interp = _need_bool("have_interp", have_interp)
    is_js_arch = _need_bool("is_js_arch", is_js_arch)
    ghc_dynamic = _need_bool("ghc_dynamic", ghc_dynamic)
    if not isinstance(cases, list):
        raise GateRefused(
            "cases must be a list, got %s" % (type(cases).__name__,)
        )

    moved: List[Dict[str, Any]] = []
    unmoved_expect_fail: List[str] = []
    unmoved_run: List[str] = []
    blocked: List[Dict[str, Any]] = []

    seen_ids: set = set()
    for case in cases:
        if not isinstance(case, dict):
            raise GateRefused(
                "every case must be an object, got %r" % (case,)
            )
        test_id = case.get("id")
        if type(test_id) is not str or not test_id:
            raise GateRefused("every case needs a non-empty string 'id'")
        if test_id in seen_ids:
            raise GateRefused("duplicate case id %r" % (test_id,))
        seen_ids.add(test_id)
        gates = _case_gates(case)
        raw = case.get("raw")
        if raw is not None and raw not in _VALID_RAW:
            raise GateRefused("case %r has invalid raw %r" % (test_id, raw))

        old_th = legacy_req_th_disposition(have_interp, is_js_arch, ghc_dynamic)
        new_th = req_th_disposition(have_th, have_interp, is_js_arch, ghc_dynamic)
        new_interp = req_interp_disposition(have_interp)
        old_fail = ("req_th" in gates and old_th["expect_fail"]) or (
            "req_interp" in gates and not have_interp
        )
        new_fail = ("req_th" in gates and new_th["expect_fail"]) or (
            "req_interp" in gates and new_interp["expect_fail"]
        )

        if "req_interp" in gates and "req_th" not in gates and old_fail != new_fail:
            raise GateRefused(
                "req_interp-only test %r moved (%r -> %r): "
                "have_interp handling must stay untouched" % (test_id, old_fail, new_fail)
            )
        if old_fail != new_fail:
            entry = {
                "id": test_id,
                "gates": gates,
                "old_expect_fail": old_fail,
                "new_expect_fail": new_fail,
                "raw": raw,
            }
            if old_fail and not new_fail and raw == "fail":
                blocked.append(entry)
            else:
                moved.append(entry)
        elif new_fail:
            unmoved_expect_fail.append(test_id)
        else:
            unmoved_run.append(test_id)

    if blocked:
        raise GateRefused(
            "%d moved test(s) raw-fail while losing expect_fail "
            "(promotion refused): %s"
            % (len(blocked), [b["id"] for b in blocked][:5])
        )
    return {
        "lane": {
            "have_th": have_th,
            "have_interp": have_interp,
            "is_js_arch": is_js_arch,
            "ghc_dynamic": ghc_dynamic,
        },
        "total": len(cases),
        "moved": moved,
        "moved_count": len(moved),
        "unmoved_expect_fail": unmoved_expect_fail,
        "unmoved_run": unmoved_run,
    }


def main(argv: Optional[List[str]] = None) -> int:
    """CLI: ``--cases <json>`` plus lane flags; prints the impact report."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", help="JSON file: list of {id, gates, raw?}")
    parser.add_argument(
        "--have-th",
        choices=("true", "false", "auto"),
        default="auto",
        help="'auto' (default) keeps the historical None derivation",
    )
    parser.add_argument("--have-interp", action="store_true")
    parser.add_argument("--js-arch", action="store_true")
    parser.add_argument("--ghc-dynamic", action="store_true")
    args = parser.parse_args(argv)

    have_th = {"true": True, "false": False, "auto": None}[args.have_th]
    if args.cases:
        with open(args.cases, encoding="utf-8") as fh:
            cases = json.load(fh)
    else:
        cases = [
            {"id": "th:TH_mkName", "gates": ["req_th"], "raw": "pass"},
            {"id": "ghci:ghci001", "gates": ["req_interp"], "raw": "fail"},
            {"id": "basic:arith001", "gates": [], "raw": "pass"},
        ]
    try:
        report = report_gate_impact(
            cases,
            have_th,
            args.have_interp,
            args.js_arch,
            args.ghc_dynamic,
        )
    except GateRefused as exc:
        print("GATE REFUSED: %s" % (exc,), file=sys.stderr)
        return 2
    json.dump(report, sys.stdout, indent=2, sort_keys=True)
    sys.stdout.write("\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
