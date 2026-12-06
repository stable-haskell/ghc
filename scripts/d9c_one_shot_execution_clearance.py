#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""One-shot D9c execution-clearance binding and deny-by-default gates (non-live).

P0-03 and D9C-IMPL-P1-06 remain open probe-outcome labels until a supervised
diagnostic capture; this module never pre-closes them. Exact nix-daemon
PID-to-drv-token association is optional telemetry (see
ATTRIBUTION_PID_TO_DRV_TOKEN_*), not a Goal 0020 launch blocker and not a
gate on standing-auth AC6 work. Standing Goal 0020 AGENTS.md rule-14 limits
are an outer envelope; the diagnostic probe attempt uses contract caps
within that envelope.
"""
from __future__ import annotations

import hashlib
import json
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping, Sequence

ROOT = Path(__file__).resolve().parents[1]

# AGENTS.md Goal 0020 standing supervised-capture envelope (rule 14).
STANDING_GOAL_0020_WALL_SECONDS = 14400
STANDING_GOAL_0020_NO_OUTPUT_SECONDS = 3600
STANDING_GOAL_0020_MAX_JOBS = 1
STANDING_GOAL_0020_CORES = 4

# Necessity audit demotion (045000Z): association is diagnostic telemetry only.
ATTRIBUTION_PID_TO_DRV_TOKEN_ROLE = "optional_telemetry"
ATTRIBUTION_PID_TO_DRV_TOKEN_IS_LAUNCH_BLOCKER = False
ATTRIBUTION_DEMOTION_EVIDENCE_ID = (
    "2026-08-29T045000Z-0020-rev47-attribution-pid-token-demotion-decision"
)

PARENT_V5_CONTRACT = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-28T120000Z-0020-rev47-d9c-live-attribution-probe-contract-v5"
    / "probe-contract.json"
)
PARENT_V5_CONTRACT_SHA256 = (
    "c7d3d0dada9158bdcab69e228b4ca4787545bf161ba79ba6a7357e9bccca7422"
)
DENIAL_003500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-27T003500Z-0020-rev47-d9c-live-attribution-probe-execution"
    / "execution-clearance-findings.json"
)
DENIAL_003500Z_SHA256 = (
    "cdb4749af7bf952d92738bde6210b8576781fac7c9e9cec2fd7f8f4448549013"
)

BOUND_INTEGRATION_COMMITS = {
    "slice3_builder_set": "3e6105d2d787cab0e68ab1e7bf80c9bb142a9a59",
    "slice4_daemon_tree": "b175bd029db7c2a5d31e62a0d925554732ceb72b",
    "clearance_prep_hard_split": "90fac9da3064731c7e3d4eb4402f97cb3c6ba7d3",
    "clearance_prep_progress": "9bcb765f2b2132b63ce4e8809c1b1e69570258b5",
    "poll_reap_correction": "8ba1b77d556174b65476c9f750046baf6896fa89",
    "serial_gate_replacement": "8054ac10269e6a9506775c7f2436a663969e32b1",
    "root_manifest_bind": "78e2aeefb788df644ddce993a290dc856ab90aa1",
    "soft_continue_remediation": "6f70cd36a35534565f4c4efa5ce2df2dd5aa6b6b",
    "deny_only_083000Z": "541c58fcaf8676241cf5ddc40f562c71f9b0a83c",
    "review_446": "69c40007fef6dc08917f97293d9f10a223245d54",
    "fast_client_exit_diagnosis": "f5527eabaa4a2c873f2f97dbded43ee705fbe0a4",
    "boundary_harness_correction": "758d2f5b76a904f110aa3399b3c10dac4ff6adfa",
    "candidate_identity_abort_fix": "5a934f820aa76b466aaeb9c4f9ea1c785a44f16e",
}

REQUIRED_RUNNER_PATHS = {
    "d9c_live_attribution_probe.py": ROOT / "scripts" / "d9c_live_attribution_probe.py",
    "agent_supervisor.py": ROOT / "scripts" / "agent_supervisor.py",
    "d9c_supervision_contract.py": ROOT / "scripts" / "d9c_supervision_contract.py",
    "owned_process_group_lease.py": ROOT / "scripts" / "owned_process_group_lease.py",
}

ONE_SHOT_EVIDENCE_ID = (
    "2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)

# Authoritative staged-package digest command (binary-safe). Plain
# ``git diff --cached`` without ``--binary`` is never authoritative.
STAGED_DIFF_SHA256_COMMAND = "git diff --cached --binary"
NON_BINARY_STAGED_DIFF_SHA256 = (
    "bbd6b3e71a6c865e9f2ee20966b27897c0412663a0307583339ee354d90e67b6"
)


class OneShotClearanceError(ValueError):
    pass


@dataclass(frozen=True)
class StandingGoal0020Limits:
    wall_seconds: int
    no_output_seconds: int
    max_jobs: int
    cores: int
    offline: bool
    rebuild: bool
    one_attempt: bool


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def compute_staged_diff_sha256(
    *,
    cwd: Path | None = None,
) -> str:
    """SHA-256 of ``git diff --cached --binary`` bytes (authoritative package digest)."""
    import subprocess

    root = cwd if cwd is not None else ROOT
    patch = subprocess.check_output(
        ["git", "diff", "--cached", "--binary"],
        cwd=root,
    )
    return hashlib.sha256(patch).hexdigest()


def assert_staged_diff_binding(
    *,
    digest: str,
    command: str,
    rejected_non_binary_digest: str | None = NON_BINARY_STAGED_DIFF_SHA256,
) -> None:
    if command != STAGED_DIFF_SHA256_COMMAND:
        raise OneShotClearanceError(
            "staged_diff_sha256_command must be exactly "
            f"{STAGED_DIFF_SHA256_COMMAND!r}, got {command!r}"
        )
    if not isinstance(digest, str) or len(digest) != 64:
        raise OneShotClearanceError("staged_diff_sha256 must be a 64-char hex digest")
    if rejected_non_binary_digest is not None and digest == rejected_non_binary_digest:
        raise OneShotClearanceError(
            "staged_diff_sha256 must not reuse the invalidated non-binary digest "
            f"{rejected_non_binary_digest}"
        )


def standing_goal_0020_limits() -> StandingGoal0020Limits:
    return StandingGoal0020Limits(
        wall_seconds=STANDING_GOAL_0020_WALL_SECONDS,
        no_output_seconds=STANDING_GOAL_0020_NO_OUTPUT_SECONDS,
        max_jobs=STANDING_GOAL_0020_MAX_JOBS,
        cores=STANDING_GOAL_0020_CORES,
        offline=True,
        rebuild=False,
        one_attempt=True,
    )


def verify_parent_v5_contract_bytes(path: Path = PARENT_V5_CONTRACT) -> str:
    digest = sha256_file(path)
    if digest != PARENT_V5_CONTRACT_SHA256:
        raise OneShotClearanceError(
            f"parent v5 contract hash mismatch: {digest} != {PARENT_V5_CONTRACT_SHA256}"
        )
    return digest


def verify_denial_003500Z_provenance(path: Path = DENIAL_003500Z) -> str:
    digest = sha256_file(path)
    if digest != DENIAL_003500Z_SHA256:
        raise OneShotClearanceError(
            f"003500Z denial hash mismatch: {digest} != {DENIAL_003500Z_SHA256}"
        )
    return digest


def runner_supervisor_hashes() -> dict[str, str]:
    return {name: sha256_file(path) for name, path in REQUIRED_RUNNER_PATHS.items()}


def assert_attempt_caps_within_standing_envelope(
    *,
    wall_seconds: int,
    no_output_seconds: int,
) -> None:
    limits = standing_goal_0020_limits()
    if wall_seconds > limits.wall_seconds:
        raise OneShotClearanceError(
            f"attempt wall_seconds {wall_seconds} exceeds standing "
            f"{limits.wall_seconds}"
        )
    if no_output_seconds > limits.no_output_seconds:
        raise OneShotClearanceError(
            f"attempt no_output_seconds {no_output_seconds} exceeds standing "
            f"{limits.no_output_seconds}"
        )
    if no_output_seconds > wall_seconds:
        raise OneShotClearanceError("no_output_seconds must be <= wall_seconds")


def _fold_client_argv_shape(argv: list[str]) -> dict[str, object]:
    """Single-pass fold of the standing-shape argv facts.

    One scan collects flag membership, adjacent ``--option`` triples, and the
    first ``--max-jobs``/``--cores`` value slots, replacing the former repeated
    ``in`` scans, ``list.index`` rescans, and two sliding-window passes.
    """
    present: set[str] = set()
    substitute_triple = False
    sandbox_triple = False
    jobs_value: str | None = None
    jobs_seen = False
    cores_value: str | None = None
    cores_seen = False
    argc = len(argv)
    for index, token in enumerate(argv):
        present.add(token)
        if token == "--max-jobs" and not jobs_seen:
            jobs_seen = True
            jobs_value = argv[index + 1] if index + 1 < argc else None
        elif token == "--cores" and not cores_seen:
            cores_seen = True
            cores_value = argv[index + 1] if index + 1 < argc else None
        if index + 2 < argc and token == "--option":
            if argv[index + 1] == "substitute" and argv[index + 2] == "false":
                substitute_triple = True
            if argv[index + 1] == "sandbox" and argv[index + 2] == "true":
                sandbox_triple = True
    return {
        "present": present,
        "substitute_triple": substitute_triple,
        "sandbox_triple": sandbox_triple,
        "jobs_seen": jobs_seen,
        "jobs_value": jobs_value,
        "cores_seen": cores_seen,
        "cores_value": cores_value,
    }


def assert_client_argv_standing_shape(client_argv: Sequence[str]) -> None:
    argv = list(client_argv)
    shape = _fold_client_argv_shape(argv)
    present = shape["present"]
    assert isinstance(present, set)
    if "--offline" not in present:
        raise OneShotClearanceError("client argv must include --offline")
    if "--rebuild" in present:
        raise OneShotClearanceError("client argv must not include --rebuild")
    if "--impure" in present:
        raise OneShotClearanceError("client argv must not include --impure")
    joined = " ".join(argv)
    if "--max-jobs" not in present:
        raise OneShotClearanceError("client argv must include --max-jobs")
    if shape["jobs_value"] != "1":
        raise OneShotClearanceError("client argv --max-jobs must be 1")
    if "--cores" not in present:
        raise OneShotClearanceError("client argv must include --cores")
    if shape["cores_value"] != "4":
        raise OneShotClearanceError("client argv --cores must be 4")
    if "--option substitute false" not in joined.replace("  ", " "):
        # tolerate separate tokens
        if not shape["substitute_triple"]:
            raise OneShotClearanceError(
                "client argv must include --option substitute false"
            )

    if not shape["sandbox_triple"]:
        raise OneShotClearanceError(
            "client argv must include --option sandbox true"
        )
    assert_client_argv_requests_derivation_outputs(argv)


# Stimulus / standing one-shot installable must name the single ``out`` output.
# Verified: bare ``.drv`` only substitutes the .drv; ``.drv^out`` realises outputs.
REQUIRED_DRV_OUTPUT_SELECTOR = "out"


def nix_installable_is_bare_store_drv(installable: str) -> bool:
    """True when *installable* is a store ``.drv`` path with no output selector.

    Verified against Nix 2.35 ``nix build <store-path.drv>``: the client treats
    the path as an already-present store object to substitute/ensure, not as a
    request to realise derivation outputs. Output installables use ``^``
    selectors (standing form: ``.drv^out``).
    """
    if not isinstance(installable, str) or not installable:
        return False
    if "^" in installable:
        return False
    return installable.endswith(".drv")


def parse_drv_output_installable(installable: str) -> tuple[str, str] | None:
    """Return ``(drv_path, selector)`` for ``…/*.drv^selector``, else ``None``."""
    if not isinstance(installable, str) or "^" not in installable:
        return None
    base, selector = installable.rsplit("^", 1)
    if not base.endswith(".drv"):
        return None
    return base, selector


def client_argv_final_installable(client_argv: Sequence[str]) -> str:
    if not client_argv:
        raise OneShotClearanceError("client argv is empty")
    last = client_argv[-1]
    if not isinstance(last, str) or not last:
        raise OneShotClearanceError("client argv final installable missing")
    return last


def assert_client_argv_requests_derivation_outputs(
    client_argv: Sequence[str],
) -> None:
    """Fail closed unless the final installable is exactly ``<store.drv>^out``.

    Bare ``.drv``, empty ``^``, ``^*``, and other selectors are rejected so a
    bare drv path cannot regain clearance through standing shape or the schema-6
    AUTHORIZED preflight / pre-Popen boundary. Not used by generic resolve.
    """
    installable = client_argv_final_installable(client_argv)
    if nix_installable_is_bare_store_drv(installable):
        raise OneShotClearanceError(
            "client argv final installable is a bare store .drv path; "
            "nix build will not realise outputs (need .drv^out)"
        )
    parsed = parse_drv_output_installable(installable)
    if parsed is None:
        raise OneShotClearanceError(
            "client argv final installable must be a store .drv^out path"
        )
    _drv_path, selector = parsed
    if selector == "":
        raise OneShotClearanceError(
            "client argv final installable has empty output selector after ^"
        )
    if selector != REQUIRED_DRV_OUTPUT_SELECTOR:
        raise OneShotClearanceError(
            "client argv final installable must use ^"
            f"{REQUIRED_DRV_OUTPUT_SELECTOR} selector, got ^{selector!s}"
        )


def verify_one_shot_execution_review(
    review: Mapping[str, object],
    *,
    contract_hash: str,
    evidence_id: str = ONE_SHOT_EVIDENCE_ID,
    require_permitted: bool = False,
) -> tuple[bool, str]:
    """Deny-by-default verifier for the one-shot clearance package.

    When require_permitted is False (default package tests), both permission
    fields must be false. When True (launch gate), both must be true for exactly
    one attempt.
    """
    if review.get("schema_version") != 1:
        return False, "schema_version must be 1"
    if review.get("evidence_id") != evidence_id:
        return False, "evidence_id mismatch"
    if review.get("contract_hash") != contract_hash:
        return False, "contract_hash mismatch"
    if review.get("one_attempt_only") is not True:
        return False, "one_attempt_only must be true"
    if review.get("attempt_budget") != 1:
        return False, "attempt_budget must be 1"
    if review.get("retry_permitted") is not False:
        return False, "retry_permitted must be false"
    if review.get("push_permitted") is not False:
        return False, "push_permitted must be false"
    if review.get("rev47_build_permitted") is not False:
        return False, "rev47_build_permitted must be false"
    if review.get("wire20_permitted") is not False:
        return False, "wire20_permitted must be false"

    probe_ok = review.get("probe_execution_permitted") is True
    live_ok = review.get("live_probe_permitted") is True
    if require_permitted:
        if not probe_ok:
            return False, "probe_execution_permitted is not true"
        if not live_ok:
            return False, "live_probe_permitted is not true"
        if review.get("clearance_granted") is not True:
            return False, "clearance_granted is not true"
        if review.get("launchable") is not True:
            return False, "launchable is not true"
    else:
        if review.get("probe_execution_permitted") is not False:
            return False, "deny-by-default: probe_execution_permitted must be false"
        if review.get("live_probe_permitted") is not False:
            return False, "deny-by-default: live_probe_permitted must be false"
        if review.get("clearance_granted") is not False:
            return False, "deny-by-default: clearance_granted must be false"
        if review.get("launchable") is not False:
            return False, "deny-by-default: launchable must be false"

    # Outcome-based open obligations — never pre-closed by clearance paperwork.
    if review.get("p0_03_status") != "open_outcome_based_until_capture":
        return False, "p0_03_status must remain open_outcome_based_until_capture"
    if review.get("d9c_impl_p1_06_status") != "open_outcome_based_until_capture":
        return False, "d9c_impl_p1_06_status must remain open_outcome_based_until_capture"

    bound = review.get("bound_integration_commits")
    if not isinstance(bound, Mapping):
        return False, "missing bound_integration_commits"
    for key, expected in BOUND_INTEGRATION_COMMITS.items():
        if bound.get(key) != expected:
            return False, f"bound commit mismatch for {key}"

    if review.get("parent_v5_contract_sha256") != PARENT_V5_CONTRACT_SHA256:
        return False, "parent_v5_contract_sha256 mismatch"
    if review.get("denial_003500Z_sha256") != DENIAL_003500Z_SHA256:
        return False, "denial_003500Z_sha256 mismatch"

    runners = review.get("runner_supervisor_hashes")
    if not isinstance(runners, Mapping):
        return False, "missing runner_supervisor_hashes"
    expected_runners = runner_supervisor_hashes()
    for name, digest in expected_runners.items():
        if runners.get(name) != digest:
            return False, f"runner hash mismatch for {name}"

    standing = review.get("standing_goal_0020_limits")
    if not isinstance(standing, Mapping):
        return False, "missing standing_goal_0020_limits"
    limits = standing_goal_0020_limits()
    if standing.get("wall_seconds") != limits.wall_seconds:
        return False, "standing wall_seconds mismatch"
    if standing.get("no_output_seconds") != limits.no_output_seconds:
        return False, "standing no_output_seconds mismatch"
    if standing.get("max_jobs") != limits.max_jobs:
        return False, "standing max_jobs mismatch"
    if standing.get("cores") != limits.cores:
        return False, "standing cores mismatch"
    if standing.get("offline") is not True:
        return False, "standing offline must be true"
    if standing.get("rebuild") is not False:
        return False, "standing rebuild must be false"
    if standing.get("one_attempt") is not True:
        return False, "standing one_attempt must be true"

    ops = review.get("operational_obligations")
    if not isinstance(ops, Mapping):
        return False, "missing operational_obligations"
    for key in (
        "process_group_cleanup",
        "preserve_incomplete_evidence",
        "restore_temporary_wiring",
        "post_run_gates",
    ):
        if ops.get(key) is not True:
            return False, f"operational_obligations.{key} must be true"

    command = review.get("staged_diff_sha256_command")
    if command != STAGED_DIFF_SHA256_COMMAND:
        return False, "staged_diff_sha256_command must be git diff --cached --binary"

    # Full staged-package SHA is external-only; in-tree reviews must not embed it.
    if review.get("authoritative_staged_diff_sha256_location") not in (
        None,
        "external_only",
    ):
        return False, "authoritative_staged_diff_sha256_location must be external_only"
    digest = review.get("reviewed_staged_diff_sha256")
    if digest is not None:
        if digest == NON_BINARY_STAGED_DIFF_SHA256:
            return False, "reviewed_staged_diff_sha256 is the invalidated non-binary digest"
        return False, "in-tree review must not embed reviewed_staged_diff_sha256"

    return True, ""


def verify_exact_bindings_record(
    bindings: Mapping[str, object],
    *,
    require_digest: bool = False,
) -> tuple[bool, str]:
    """In-tree exact-bindings name the binary-safe command; full SHA is external-only.

    When require_digest is True, ``reviewed_staged_diff_sha256`` is validated for an
    *external* binding record (never for the staged package itself).
    """
    if bindings.get("staged_diff_sha256_command") != STAGED_DIFF_SHA256_COMMAND:
        return False, "staged_diff_sha256_command must be git diff --cached --binary"
    if bindings.get("non_binary_staged_diff_sha256_invalidated") != NON_BINARY_STAGED_DIFF_SHA256:
        return False, "must record invalidated non-binary digest provenance"
    if bindings.get("authoritative_staged_diff_sha256_location") not in (
        None,
        "external_only",
    ):
        return False, "authoritative_staged_diff_sha256_location must be external_only"
    digest = bindings.get("reviewed_staged_diff_sha256")
    if not require_digest:
        if digest is not None:
            return False, "in-tree bindings must not embed reviewed_staged_diff_sha256"
        if digest == NON_BINARY_STAGED_DIFF_SHA256:
            return False, "reviewed_staged_diff_sha256 is the invalidated non-binary digest"
        return True, ""
    if not isinstance(digest, str) or len(digest) != 64:
        return False, "reviewed_staged_diff_sha256 missing or malformed"
    if digest == NON_BINARY_STAGED_DIFF_SHA256:
        return False, "reviewed_staged_diff_sha256 is the invalidated non-binary digest"
    return True, ""


def verify_external_staged_diff_binding(
    binding: Mapping[str, object],
    *,
    expected_digest: str,
) -> tuple[bool, str]:
    """Validate an external-only exact binding against a frozen staged digest."""
    ok, detail = verify_exact_bindings_record(binding, require_digest=True)
    if not ok:
        return False, detail
    if binding.get("authoritative_staged_diff_sha256_location") != "external_only":
        return False, "external binding must declare authoritative_staged_diff_sha256_location=external_only"
    if binding.get("reviewed_staged_diff_sha256") != expected_digest:
        return False, "external reviewed_staged_diff_sha256 mismatch"
    try:
        assert_staged_diff_binding(
            digest=expected_digest,
            command=str(binding["staged_diff_sha256_command"]),
        )
    except OneShotClearanceError as exc:
        return False, str(exc)
    return True, ""


def load_json(path: Path) -> dict[str, object]:
    raw = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(raw, dict):
        raise OneShotClearanceError(f"expected object in {path}")
    return raw
