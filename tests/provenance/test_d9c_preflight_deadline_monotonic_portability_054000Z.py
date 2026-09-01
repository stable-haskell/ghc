#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Portability: test preflight clocks must not use absolute/zero monotonic starts.

054 Nix `make ready` FAILED (29 failures / 17 errors) because helpers called
``PreflightDeadline.from_deadlines(..., started_monotonic=0.0)`` so
``deadline_monotonic=30.0``. Host Python 3.9 ``time.monotonic`` ~0.03 is not
expired; Nix Python 3.12 ~1.87e6 is expired. Production default ``None`` uses
the current monotonic. Operator-approved smallest repair: p0 current-monotonic
helpers + inject ``monotonic_now`` at the audit2 default-bound seam.

Do not weaken assertions. Do not change production ``from_deadlines`` semantics.
"""
from __future__ import annotations

import inspect
import sys
import time
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_subprocess_budget import PreflightDeadline  # noqa: E402
from d9c_supervision_contract import (  # noqa: E402
    d9c_supervision_deadlines_from_probe_contract,
)
from d9c_live_attribution_probe import load_probe_contract  # noqa: E402

NIX_LIKE_EPOCH = 1_869_302.0
HELPER_MODULES = (
    "tests.provenance.test_d9c_live_attribution_probe_execution_preflight",
    "tests.provenance.test_d9c_live_attribution_probe_impl",
    "tests.provenance.test_d9c_live_attribution_probe_p1_regressions",
    "tests.provenance.test_d9c_live_attribution_probe_p1_audit2_regressions",
    "tests.provenance.test_d9c_live_attribution_probe_p1_audit3_regressions",
    "tests.provenance.test_d9c_live_attribution_probe_execution_review_binding",
)


def _deadlines():
    return d9c_supervision_deadlines_from_probe_contract(load_probe_contract())


class ZeroStartExpiresUnderLargeEpochTests(unittest.TestCase):
    """Characterization: absolute 0.0 start is expired on a Nix-like clock."""

    def test_zero_started_monotonic_expires_under_large_epoch(self) -> None:
        deadline = PreflightDeadline.from_deadlines(
            _deadlines(), started_monotonic=0.0
        )
        self.assertTrue(deadline.expired(now=NIX_LIKE_EPOCH))
        self.assertEqual(deadline.deadline_monotonic, 30.0)

    def test_absolute_fake_start_expires_when_real_monotonic_is_large(self) -> None:
        deadline = PreflightDeadline.from_deadlines(
            _deadlines(), started_monotonic=1000.0
        )
        self.assertTrue(deadline.expired(now=NIX_LIKE_EPOCH))


class PortablePositiveCoverageTests(unittest.TestCase):
    """Production default and current-monotonic start stay live."""

    def test_production_none_start_uses_injected_clock_and_is_not_expired(self) -> None:
        deadline = PreflightDeadline.from_deadlines(
            _deadlines(),
            started_monotonic=None,
            monotonic_now=lambda: NIX_LIKE_EPOCH,
        )
        self.assertFalse(deadline.expired(now=NIX_LIKE_EPOCH))
        self.assertFalse(deadline.expired(now=NIX_LIKE_EPOCH + 29.0))
        self.assertTrue(deadline.expired(now=NIX_LIKE_EPOCH + 30.0))

    def test_p0_pattern_current_monotonic_is_not_expired(self) -> None:
        start = time.monotonic()
        deadline = PreflightDeadline.from_deadlines(
            _deadlines(), started_monotonic=start
        )
        self.assertFalse(deadline.expired())


class HelperSourcePortabilityTests(unittest.TestCase):
    """Failing-first: the six helpers must not pin started_monotonic=0.0."""

    def test_six_helpers_do_not_pin_started_monotonic_zero(self) -> None:
        for name in HELPER_MODULES:
            mod = __import__(name, fromlist=["_preflight_deadline"])
            src = inspect.getsource(mod._preflight_deadline)
            self.assertNotIn(
                "started_monotonic=0.0",
                src,
                msg=f"{name}._preflight_deadline still pins epoch 0.0",
            )
            self.assertIn("time.monotonic()", src, msg=name)


class DefaultBoundClockSeamTests(unittest.TestCase):
    """mock.patch('time.monotonic') does not rebind a default argument."""

    def test_default_bound_time_monotonic_ignores_module_patch(self) -> None:
        def bound(now=time.monotonic):
            return now()

        with mock.patch("time.monotonic", return_value=1000.0):
            got = bound()
        self.assertNotEqual(got, 1000.0)

    def test_audit2_all_ok_observer_injects_monotonic_now(self) -> None:
        import tests.provenance.test_d9c_live_attribution_probe_p1_audit2_regressions as audit2

        src = inspect.getsource(
            audit2.D9cLiveAttributionProbeP1Audit2RegressionTests.test_all_ok_poll_yields_ok_worst_state_and_classification
        )
        self.assertIn("monotonic_now=", src)


if __name__ == "__main__":
    unittest.main()
