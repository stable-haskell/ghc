#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""emit_boot_consumer_record: mint, validate, or audit the v1 boot-closure
producer/consumer separation record (``bootlib.consumer.json``).

The boot docs stay exactly as produced (the index keeps the true
producer frontend SHA; they are never rebuilt through a branch that
would record the current frontend SHA over old bytes) while the
installed frontend is the current consumer build. This record is the
single explicit bridge between the two: it binds the producer index
bytes to the consumer frontend bytes plus the ordered doc rows.

Modes (only the standard library is used; no Nix, no network, no
execution beyond the local ``python -m jstg2`` validator, plus the
in-repo ``demo_bootlib_index`` receipt verifier for ``--reuse-receipt``):

- mint: full-validate every installed copy named by the snapshot
  index (``python -m jstg2`` must accept each one; Main-program
  documents and pin mismatches refuse), verify every live SHA the
  caller attests, then write the record atomically. Any failure
  refuses (exit 2) with nothing written.
- mint ``--reuse-receipt RECEIPT``: skip the per-document
  ``python -m jstg2`` runs and instead require the existing
  ``validation-receipt.json`` to be byte-identical to the qualified
  historical receipt (index a0b6d397, producer frontend 830f1a5c,
  207 docs, receipt SHA-256 8cfaa4c3...), verified FRESH through the
  byte-consuming ``demo_bootlib_index._reuse_check_bytes`` seam
  (index SHA, ordered doc bytes, profile, producer frontend bytes,
  validator files plus schema, interpreter identity, and jsonschema
  closure all fresh) over a single capped immutable receipt snapshot
  (one RECORD_CAP+1 bounded read; byte-seam verification, parse and
  output hash all use the same bytes; no receipt path or temporary
  copy is ever handed to the verifier). Any other bytes
  refuse even when FRESH relative to themselves: a FRESH verdict
  alone never proves the historical validation ran, so a newly
  fabricated FRESH receipt for the same corpus must never mint a
  jstg2/accepted claim citable as that acceptance. Live new consumer
  identity is still hashed and compared, old producer provenance is
  retained from the live index, and per-document Main-program plus pin
  checks still run over snapshot bytes. Any absent, stale, tampered,
  non-historical, or unqualified input refuses (exit 2) with nothing
  written. The minted record keeps ``tool=jstg2`` /
  ``result=accepted`` / ``docs_validated=207`` truthfully for the
  qualified historical receipt and additionally records
  ``reuse=validation-receipt`` plus the receipt SHA, so the reuse is
  explicit and the gate's independent per-compile validation is still
  required (a record is never proof).
- ``--validate PATH``: strict grammar check of an existing record
  (exit 0 iff it parses exactly like the native reader).
- ``--audit``: read-only cross-check of a record against live files
  (index bytes, both frontend binaries, ordered index rows).

Usage::

    python3 scripts/emit_boot_consumer_record.py \\
        --snapshot-dir DIR --producer-frontend PATH \\
        --producer-frontend-sha 64HEX --consumer-frontend PATH \\
        --consumer-frontend-sha 64HEX --producer-index-sha 64HEX \\
        --ghc-version 9.14 --jstg-abi jstg-2.2-draft --out PATH \\
        [--reuse-receipt RECEIPT --validator-home DIR]
    python3 scripts/emit_boot_consumer_record.py --validate PATH
    python3 scripts/emit_boot_consumer_record.py --audit \\
        --snapshot-dir DIR --record PATH --producer-frontend PATH \\
        --consumer-frontend PATH

``--snapshot-dir`` holds ``bootlib.index.json`` plus the installed
``docs/`` copies the index rows name. ``--producer-frontend`` must be
the actual producer binary whose live bytes equal both
``--producer-frontend-sha`` and the index profile ``frontend_sha256``;
``--consumer-frontend`` live bytes must equal
``--consumer-frontend-sha``. ``--producer-index-sha`` must equal the
live index bytes. The record stores SHAs plus the ordered relative
doc rows copied from the index; absolute snapshot paths are never
recorded, so an installed tree still matches after a plain copy.
"""
from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

TOOL = "emit_boot_consumer_record.py"

SCHEMA = 1
TOP_KEYS = ("consumer", "docs", "producer", "profile", "schema", "validation")

# Note [B3 hoisted key order]
# ``grammar_problem`` runs per record; sorting the six expected keys on
# every call is pure overhead. The sorted order is a module constant so
# validation stays O(N) in the record size with O(1) key-shape work.
_TOP_KEYS_SORTED = sorted(TOP_KEYS)
HEX_CHARS = frozenset("0123456789abcdef")
RECORD_CAP = 1048576
DOC_TIMEOUT = 300

# Qualified historical receipt that receipt reuse is bound to. Goal
# 0029 (~l3087) records the historical acceptance of the old-producer
# receipt (index a0b6d397, producer frontend 830f1a5c, 207 docs,
# receipt bytes SHA-256 8cfaa4c3...) as preserved bytes verified FRESH
# on the exact bound interpreter, validator, index and documents, and
# explicitly says no original minting runlog was found. Reuse mints a
# consumer record claiming jstg2/accepted ONLY for these exact receipt
# bytes, verified FRESH, without rerunning jstg2: pinning the accepted
# bytes does not independently prove the historical minting run, it
# binds reuse to the accepted evidence so a newly fabricated FRESH
# receipt for the same corpus cannot be cited as that acceptance.
# FRESH plus the byte pin together bind the live validator,
# interpreter, index and docs to the historical acceptance (the pinned
# receipt already binds the historical validator/interpreter bindings;
# FRESH requires the live ones to match it). Any other bytes (e.g. a
# fresh self-minted receipt for the same index/producer/count, even
# when FRESH relative to itself, or synthetic 1-2 doc stubs) refuse: a
# FRESH verdict alone authenticates freshness, never that the
# historical validation ran. Every use still performs its own
# independent validation (per-document Main-program plus pin checks
# here; the native BootValidation gate plus authorizeBootConsumer plus
# audit at use); the record is never proof. A future producer needs an
# explicit code plus goal revision with a new full validation, never
# silent reuse.
QUALIFIED_PRODUCER_INDEX_SHA256 = (
    "a0b6d3977c18ce892c0383dbabdf30d005af85bcc0e3c8b990f244aa084f14e1"
)
QUALIFIED_PRODUCER_FRONTEND_SHA256 = (
    "830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e"
)
QUALIFIED_DOC_COUNT = 207
QUALIFIED_RECEIPT_SHA256 = (
    "8cfaa4c3796ad8ab519bfa24b222a0263a6ba1506b86135c8daaece118ce8047"
)


def refuse(message: str) -> int:
    """Report a refusal on stderr; all refusals exit nonzero (2)."""
    print(f"{TOOL}: refusing: {message}", file=sys.stderr)
    return 2


def check_sha(label: str, value: str) -> str | None:
    """Return a refusal message for a bad 64-hex SHA, else None."""
    if len(value) != 64 or any(c not in HEX_CHARS for c in value):
        return f"{label} must be exactly 64 lowercase hex digits (got {value!r})"
    return None


def sha256_file(path: Path) -> str:
    """Return the lowercase hex SHA-256 of a file's raw bytes."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def repo_root() -> Path:
    """Repo root for a script living in the repo's ``scripts/`` dir."""
    return Path(__file__).resolve().parent.parent


def _atomic_publish(out: Path, body: bytes) -> str | None:
    """Publish ``body`` to ``out`` atomically; None on success.

    On write/replace failure the owned temp file is removed and the
    error is returned; a pre-existing ``out`` and any sibling files are
    never touched. Any non-OSError propagates after the owned temp is
    removed.
    """
    try:
        out.parent.mkdir(parents=True, exist_ok=True)
    except OSError as exc:
        return f"cannot write {out}: {exc}"
    try:
        fd, tmp_name = tempfile.mkstemp(
            dir=str(out.parent), prefix=".boot-consumer-", suffix=".tmp"
        )
    except OSError as exc:
        return f"cannot write {out}: {exc}"
    try:
        with os.fdopen(fd, "wb") as handle:
            handle.write(body)
        os.replace(tmp_name, out)
    except OSError as exc:
        try:
            os.close(fd)
        except OSError:
            pass
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        return f"cannot write {out}: {exc}"
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise
    return None


def run_jstg_validator(doc: Path) -> tuple[bool, str]:
    """Accept a doc only when ``python -m jstg2 DOC`` exits 0 on its bytes."""
    try:
        proc = subprocess.run(
            [sys.executable, "-m", "jstg2", str(doc)],
            cwd=repo_root(),
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=DOC_TIMEOUT,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        return False, f"validator did not run: {exc}"
    if proc.returncode != 0:
        report = proc.stdout.strip() or f"exit {proc.returncode}"
        return False, f"validator refused (rc={proc.returncode}): {report}"
    return True, ""


def main_program_reason(doc: object) -> str | None:
    """Why a parsed JSTG document is a main-program document, else None.

    Mirrors ``scripts/demo_bootlib_index.py`` (module ``Main``; the
    ``:Main.main`` root-main binder): a library closure never carries a
    program module.
    """
    if not isinstance(doc, dict):
        return None
    module = doc.get("module")
    if isinstance(module, dict) and module.get("name") == "Main":
        return 'module.name is "Main"'
    bindings = doc.get("bindings")
    if not isinstance(bindings, list):
        return None
    for item in bindings:
        if not isinstance(item, dict):
            continue
        if item.get("kind") == "string":
            binders = [item.get("binder")]
        else:
            binds = item.get("binds")
            if not isinstance(binds, list):
                continue
            binders = [b.get("binder") for b in binds if isinstance(b, dict)]
        for binder in binders:
            if not isinstance(binder, dict):
                continue
            ident = binder.get("id")
            if (
                isinstance(ident, dict)
                and ident.get("entity") == "binding"
                and ident.get("unit") == "main"
                and ident.get("module") == ":Main"
                and ident.get("name") == "main"
                and ident.get("ns") == "v"
                and "ord" not in ident
                and "parent" not in ident
            ):
                return "root-main binder :Main.main present"
    return None


def grammar_problem(raw: bytes) -> str | None:
    """Return a refusal message for a bad v1 record body, else None."""
    if not raw:
        return "record is empty"
    if b"\x00" in raw:
        return "record carries NUL (refusing)"
    if len(raw) > RECORD_CAP:
        return f"record exceeds {RECORD_CAP} bytes (got {len(raw)})"
    try:
        value = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, ValueError) as exc:
        return f"record is not valid JSON: {exc}"
    if not isinstance(value, dict):
        return "record must be a JSON object"
    if sorted(value.keys()) != _TOP_KEYS_SORTED:
        return f"record keys must be exactly {list(TOP_KEYS)} (got {sorted(value.keys())})"
    if value.get("schema") != SCHEMA:
        return f"record schema must be {SCHEMA}"

    def section(name: str) -> dict | None:
        part = value.get(name)
        return part if isinstance(part, dict) else None

    producer = section("producer")
    consumer = section("consumer")
    profile = section("profile")
    validation = section("validation")
    if producer is None or consumer is None or profile is None or validation is None:
        return "record producer/consumer/profile/validation must be objects"
    for label, part, key in (
        ("producer.frontend_sha256", producer, "frontend_sha256"),
        ("producer.index_sha256", producer, "index_sha256"),
        ("consumer.frontend_sha256", consumer, "frontend_sha256"),
    ):
        text = part.get(key)
        if not isinstance(text, str):
            return f"record {label} must be a string"
        problem = check_sha(f"record {label}", text)
        if problem is not None:
            return problem
    if profile.get("ghc_version") != "9.14":
        return 'record profile ghc_version must be "9.14"'
    if profile.get("jstg_abi") != "jstg-2.2-draft":
        return 'record profile jstg_abi must be "jstg-2.2-draft"'
    # INV-COMP-008 epoch: when a record carries the ghc-jvm-link epoch it
    # must be the current one; a retired epoch (e.g. "2") never validates
    # as fresh. Absent stays accepted for pre-epoch records.
    epoch = profile.get("ghc_jvm_link_schema")
    if epoch is not None and epoch != "3":
        return 'record profile ghc_jvm_link_schema must be "3" (ghc-jvm-link/3 cache epoch)'
    rows = value.get("docs")
    if not isinstance(rows, list) or not rows:
        return "record docs must be a nonempty array"
    seen_paths: set[str] = set()
    for row in rows:
        if not isinstance(row, dict):
            return "record doc rows must be objects"
        path, digest = row.get("path"), row.get("sha256")
        if not isinstance(path, str) or not path or "\x00" in path:
            return "record doc path must be a nonempty NUL-free string"
        if path in seen_paths:
            return f"record docs hold a duplicate path: {path}"
        seen_paths.add(path)
        if not isinstance(digest, str):
            return "record doc sha256 must be a string"
        problem = check_sha("record doc sha256", digest)
        if problem is not None:
            return problem
    if validation.get("tool") != "jstg2":
        return 'record validation tool must be "jstg2"'
    if validation.get("result") != "accepted":
        return 'record validation result must be "accepted"'
    if validation.get("docs_validated") != len(rows):
        return "record validation docs_validated must equal the docs count"
    return None


def load_index(snapshot: Path) -> tuple[dict, list[dict], Path] | None:
    """Read and minimally shape-check the snapshot index, else None."""
    index_path = snapshot / "bootlib.index.json"
    try:
        index = json.loads(index_path.read_bytes().decode("utf-8"))
    except (OSError, ValueError):
        return None
    if not isinstance(index, dict):
        return None
    if index.get("schema") != SCHEMA:
        return None
    profile = index.get("profile")
    if not isinstance(profile, dict):
        return None
    rows = index.get("docs")
    if not isinstance(rows, list) or not rows:
        return None
    return index, rows, index_path


def read_receipt_bytes_capped(receipt_path: Path) -> tuple[bytes | None, str | None]:
    """Read the receipt file with a hard cap; never load the whole file.

    Reads at most ``RECORD_CAP + 1`` bytes: an oversized receipt is
    refused from that prefix alone without ever holding the full file
    in memory. Returns ``(bytes, None)`` on success, ``(None, reason)``
    when the file is unreadable or exceeds the cap.
    """
    try:
        with open(receipt_path, "rb") as handle:
            prefix = handle.read(RECORD_CAP + 1)
    except OSError as exc:
        return None, f"validation receipt unreadable: {exc}"
    if len(prefix) > RECORD_CAP:
        return None, f"validation receipt exceeds {RECORD_CAP} bytes"
    return prefix, None


def verify_receipt_fresh_bytes(
    index_path: Path,
    receipt_bytes: bytes,
    validator_home: Path,
    producer_frontend: Path,
) -> tuple[bool, str]:
    """Require a FRESH verdict on exactly the pinned receipt bytes.

    Invokes the byte-consuming ``demo_bootlib_index._reuse_check_bytes``
    seam in-process, which parses only these bytes and applies the
    single exact reuse binding -- no receipt path is ever handed to the
    verifier, so no mutable file or temporary copy can be swapped
    between the snapshot read and the verdict. There is deliberately no
    CLI fallback: the ``reuse`` CLI only accepts a receipt path and
    therefore cannot bind these bytes. The receipt's recorded frontend
    path is never read; the live producer binary bytes must match. Any
    exception or unavailable seam is a STALE verdict, never a crash.
    FRESH alone proves only that the receipt's bound bytes are
    unchanged, never that the historical validation ran: callers must
    additionally bind reuse to the qualified historical receipt bytes
    before minting any jstg2/accepted claim.
    """
    scripts_dir = Path(__file__).resolve().parent
    try:
        if str(scripts_dir) not in sys.path:
            sys.path.insert(0, str(scripts_dir))
        import demo_bootlib_index as reuse_mod  # type: ignore[import]

        check = getattr(reuse_mod, "_reuse_check_bytes", None)
        if not callable(check):
            return False, "receipt: STALE (receipt: verifier has no byte seam)"
        fresh, line = check(
            str(index_path),
            bytes(receipt_bytes),
            str(validator_home),
            str(producer_frontend),
        )
        return bool(fresh), str(line)
    except Exception as exc:  # noqa: BLE001 -- fail closed, never a crash
        return False, f"receipt: STALE (receipt: verifier unavailable: {exc})"


def mint_with_receipt(args: argparse.Namespace) -> int:
    """Mint the consumer record on a FRESH validation receipt (no jstg2 rerun)."""
    snapshot = Path(args.snapshot_dir)
    index_loaded = load_index(snapshot)
    if index_loaded is None:
        return refuse(f"snapshot index unreadable or wrong schema: {snapshot}")
    index, rows, index_path = index_loaded
    for label, value in (
        ("--producer-index-sha", args.producer_index_sha),
        ("--producer-frontend-sha", args.producer_frontend_sha),
        ("--consumer-frontend-sha", args.consumer_frontend_sha),
    ):
        problem = check_sha(label, value)
        if problem is not None:
            return refuse(problem)
    try:
        live_index_sha = sha256_file(index_path)
    except OSError as exc:
        return refuse(f"cannot hash snapshot index: {exc}")
    if live_index_sha != args.producer_index_sha:
        return refuse(
            f"snapshot index bytes do not match --producer-index-sha "
            f"(live {live_index_sha}, attested {args.producer_index_sha})"
        )
    profile = index.get("profile")
    assert isinstance(profile, dict)
    if profile.get("ghc_version") != args.ghc_version:
        return refuse(
            f"index ghc_version {profile.get('ghc_version')!r} != {args.ghc_version!r}"
        )
    if profile.get("jstg_abi") != args.jstg_abi:
        return refuse(
            f"index jstg_abi {profile.get('jstg_abi')!r} != {args.jstg_abi!r}"
        )
    index_front = profile.get("frontend_sha256")
    if index_front != args.producer_frontend_sha:
        return refuse(
            f"index producer frontend {index_front!r} != --producer-frontend-sha "
            f"{args.producer_frontend_sha!r}; refusing to bridge a mismatched producer"
        )
    for label, path_arg, want in (
        ("producer frontend", args.producer_frontend, args.producer_frontend_sha),
        ("consumer frontend", args.consumer_frontend, args.consumer_frontend_sha),
    ):
        candidate = Path(path_arg)
        if not candidate.is_file():
            return refuse(f"{label} binary is missing: {path_arg}")
        try:
            live = sha256_file(candidate)
        except OSError as exc:
            return refuse(f"cannot hash {label} binary: {exc}")
        if live != want:
            return refuse(
                f"{label} binary bytes do not match the attested SHA "
                f"(live {live}, attested {want})"
            )
    if live_index_sha != QUALIFIED_PRODUCER_INDEX_SHA256:
        return refuse(
            "validation receipt reuse is bound to the qualified producer "
            "closure; refusing unqualified snapshot index "
            f"(live {live_index_sha}, qualified "
            f"{QUALIFIED_PRODUCER_INDEX_SHA256})"
        )
    if args.producer_frontend_sha != QUALIFIED_PRODUCER_FRONTEND_SHA256:
        return refuse(
            "validation receipt reuse is bound to the qualified producer "
            "closure; refusing unqualified producer frontend "
            f"(attested {args.producer_frontend_sha}, qualified "
            f"{QUALIFIED_PRODUCER_FRONTEND_SHA256})"
        )
    if len(rows) != QUALIFIED_DOC_COUNT:
        return refuse(
            "validation receipt reuse is bound to the qualified producer "
            f"closure ({QUALIFIED_DOC_COUNT} docs); refusing snapshot with "
            f"{len(rows)} docs"
        )
    receipt_path = Path(args.reuse_receipt)
    receipt_bytes, read_problem = read_receipt_bytes_capped(receipt_path)
    if receipt_bytes is None:
        assert read_problem is not None
        return refuse(read_problem)
    receipt_sha = hashlib.sha256(receipt_bytes).hexdigest()
    if receipt_sha != QUALIFIED_RECEIPT_SHA256:
        return refuse(
            "validation receipt reuse is bound to the qualified historical "
            "receipt bytes; refusing non-historical receipt "
            f"(live {receipt_sha}, qualified {QUALIFIED_RECEIPT_SHA256})"
        )
    try:
        receipt = json.loads(receipt_bytes.decode("utf-8"))
    except (UnicodeDecodeError, ValueError) as exc:
        return refuse(f"validation receipt unreadable: {exc}")
    if not isinstance(receipt, dict):
        return refuse("validation receipt is not an object; refusing")
    validator_home = (
        Path(args.validator_home) if args.validator_home is not None else repo_root()
    )
    # The verifier never sees a receipt path: the FRESH verdict below
    # applies to exactly these pinned in-memory bytes (the same bytes
    # hashed into receipt_sha, parsed into receipt, and cited by the
    # minted record). No mutable temporary copy exists to substitute.
    fresh, line = verify_receipt_fresh_bytes(
        index_path, receipt_bytes, validator_home,
        Path(args.producer_frontend),
    )
    if not fresh:
        print(f"{TOOL}: {line}", file=sys.stderr)
        return refuse(
            "validation receipt is not FRESH; refusing receipt reuse "
            "(full validation remains available without --reuse-receipt)"
        )
    if receipt.get("index_sha256") != live_index_sha:
        return refuse("validation receipt index binding differs from the live index")
    frontend_block = receipt.get("frontend")
    if not isinstance(frontend_block, dict):
        return refuse("validation receipt frontend binding malformed; refusing")
    if frontend_block.get("sha256") != args.producer_frontend_sha:
        return refuse(
            "validation receipt producer binding differs from --producer-frontend-sha"
        )
    receipt_profile = receipt.get("profile")
    if not isinstance(receipt_profile, dict):
        return refuse("validation receipt profile binding malformed; refusing")
    if receipt_profile.get("frontend_sha256") != args.producer_frontend_sha:
        return refuse("validation receipt profile producer differs; refusing")
    if receipt_profile.get("ghc_version") != args.ghc_version:
        return refuse("validation receipt ghc_version differs; refusing")
    if receipt_profile.get("jstg_abi") != args.jstg_abi:
        return refuse("validation receipt jstg_abi differs; refusing")
    receipt_docs = receipt.get("docs")
    index_docs = [
        {"path": row.get("path"), "sha256": row.get("sha256")}
        for row in rows
        if isinstance(row, dict)
    ]
    if receipt_docs != index_docs:
        return refuse("validation receipt docs differ from the snapshot index rows")
    # receipt_sha is the pinned historical bytes hash computed above from
    # the same immutable snapshot; the byte-seam verification above,
    # the parse into receipt, and the output hash all bind that one
    # capped read (no receipt path or temporary copy exists).
    docs_dir = snapshot / "docs"
    ordered: list[tuple[str, str]] = []
    # Note [B3 single doc read]
    # Each installed doc used to be read twice (once to hash, once to
    # parse). One bounded read serves both the SHA-256 and the JSON parse
    # from the same bytes, halving snapshot I/O; refusal messages and
    # order are unchanged (a read failure still reports "cannot hash",
    # a decode failure still reports "unreadable").
    for position, row in enumerate(rows):
        if not isinstance(row, dict):
            return refuse(f"index doc row {position} is not an object")
        rel, digest = row.get("path"), row.get("sha256")
        if not isinstance(rel, str) or not isinstance(digest, str):
            return refuse(f"index doc row {position} has a non-string path/sha256")
        installed = docs_dir / Path(rel).name
        if not installed.is_file():
            return refuse(f"index doc is missing from the snapshot: {rel}")
        try:
            raw_doc = installed.read_bytes()
        except OSError as exc:
            return refuse(f"cannot hash installed doc {rel}: {exc}")
        live = hashlib.sha256(raw_doc).hexdigest()
        if live != digest:
            return refuse(
                f"installed doc {rel} does not match the index row "
                f"(live {live}, index {digest})"
            )
        try:
            parsed = json.loads(raw_doc.decode("utf-8"))
        except (OSError, ValueError) as exc:
            return refuse(f"installed doc {rel} unreadable after receipt reuse: {exc}")
        reason = main_program_reason(parsed)
        if reason is not None:
            return refuse(f"installed doc {rel} is a main-program document ({reason})")
        doc_profile = parsed.get("profile") if isinstance(parsed, dict) else None
        abi = doc_profile.get("jstg_abi") if isinstance(doc_profile, dict) else None
        if abi != args.jstg_abi:
            return refuse(f"installed doc {rel} profile.jstg_abi {abi!r} != {args.jstg_abi!r}")
        producer = parsed.get("producer") if isinstance(parsed, dict) else None
        ghc = producer.get("ghc") if isinstance(producer, dict) else None
        if ghc != args.ghc_version:
            return refuse(f"installed doc {rel} producer.ghc {ghc!r} != {args.ghc_version!r}")
        ordered.append((rel, digest))
    record = {
        "schema": SCHEMA,
        "producer": {
            "frontend_sha256": args.producer_frontend_sha,
            "index_sha256": args.producer_index_sha,
        },
        "consumer": {"frontend_sha256": args.consumer_frontend_sha},
        "profile": {"ghc_version": args.ghc_version, "jstg_abi": args.jstg_abi},
        "docs": [{"path": rel, "sha256": digest} for rel, digest in ordered],
        "validation": {
            "tool": "jstg2",
            "result": "accepted",
            "docs_validated": len(ordered),
            "minted_utc": datetime.datetime.now(datetime.timezone.utc).strftime(
                "%Y-%m-%dT%H:%M:%SZ"
            ),
            "reuse": "validation-receipt",
            "receipt_sha256": receipt_sha,
        },
    }
    body = (json.dumps(record, indent=1, sort_keys=True) + "\n").encode("utf-8")
    problem = grammar_problem(body)
    if problem is not None:
        return refuse(f"minted record fails strict validation: {problem}")
    out = Path(args.out)
    failure = _atomic_publish(out, body)
    if failure is not None:
        return refuse(failure)
    print(f"{TOOL}: wrote {out} ({len(ordered)} docs via receipt reuse)")
    return 0


def mint(args: argparse.Namespace) -> int:
    snapshot = Path(args.snapshot_dir)
    index_loaded = load_index(snapshot)
    if index_loaded is None:
        return refuse(f"snapshot index unreadable or wrong schema: {snapshot}")
    index, rows, index_path = index_loaded
    for label, value in (
        ("--producer-index-sha", args.producer_index_sha),
        ("--producer-frontend-sha", args.producer_frontend_sha),
        ("--consumer-frontend-sha", args.consumer_frontend_sha),
    ):
        problem = check_sha(label, value)
        if problem is not None:
            return refuse(problem)
    try:
        live_index_sha = sha256_file(index_path)
    except OSError as exc:
        return refuse(f"cannot hash snapshot index: {exc}")
    if live_index_sha != args.producer_index_sha:
        return refuse(
            f"snapshot index bytes do not match --producer-index-sha "
            f"(live {live_index_sha}, attested {args.producer_index_sha})"
        )
    profile = index.get("profile")
    assert isinstance(profile, dict)
    if profile.get("ghc_version") != args.ghc_version:
        return refuse(
            f"index ghc_version {profile.get('ghc_version')!r} != {args.ghc_version!r}"
        )
    if profile.get("jstg_abi") != args.jstg_abi:
        return refuse(
            f"index jstg_abi {profile.get('jstg_abi')!r} != {args.jstg_abi!r}"
        )
    index_front = profile.get("frontend_sha256")
    if index_front != args.producer_frontend_sha:
        return refuse(
            f"index producer frontend {index_front!r} != --producer-frontend-sha "
            f"{args.producer_frontend_sha!r}; refusing to bridge a mismatched producer"
        )
    for label, path_arg, want in (
        ("producer frontend", args.producer_frontend, args.producer_frontend_sha),
        ("consumer frontend", args.consumer_frontend, args.consumer_frontend_sha),
    ):
        candidate = Path(path_arg)
        if not candidate.is_file():
            return refuse(f"{label} binary is missing: {path_arg}")
        try:
            live = sha256_file(candidate)
        except OSError as exc:
            return refuse(f"cannot hash {label} binary: {exc}")
        if live != want:
            return refuse(
                f"{label} binary bytes do not match the attested SHA "
                f"(live {live}, attested {want})"
            )
    docs_dir = snapshot / "docs"
    ordered: list[tuple[str, str]] = []
    failures: list[str] = []
    # See Note [B3 single doc read]: one read serves the SHA-256 and the
    # JSON parse from the same bytes; refusal messages and order match.
    for position, row in enumerate(rows):
        if not isinstance(row, dict):
            return refuse(f"index doc row {position} is not an object")
        rel, digest = row.get("path"), row.get("sha256")
        if not isinstance(rel, str) or not isinstance(digest, str):
            return refuse(f"index doc row {position} has a non-string path/sha256")
        installed = docs_dir / Path(rel).name
        if not installed.is_file():
            return refuse(f"index doc is missing from the snapshot: {rel}")
        try:
            raw_doc = installed.read_bytes()
        except OSError as exc:
            return refuse(f"cannot hash installed doc {rel}: {exc}")
        live = hashlib.sha256(raw_doc).hexdigest()
        if live != digest:
            return refuse(
                f"installed doc {rel} does not match the index row "
                f"(live {live}, index {digest})"
            )
        ok, report = run_jstg_validator(installed.resolve())
        if not ok:
            failures.append(f"{rel}: {report}")
            continue
        try:
            parsed = json.loads(raw_doc.decode("utf-8"))
        except (OSError, ValueError) as exc:
            return refuse(f"installed doc {rel} unreadable after validation: {exc}")
        reason = main_program_reason(parsed)
        if reason is not None:
            return refuse(f"installed doc {rel} is a main-program document ({reason})")
        doc_profile = parsed.get("profile") if isinstance(parsed, dict) else None
        abi = doc_profile.get("jstg_abi") if isinstance(doc_profile, dict) else None
        if abi != args.jstg_abi:
            return refuse(f"installed doc {rel} profile.jstg_abi {abi!r} != {args.jstg_abi!r}")
        producer = parsed.get("producer") if isinstance(parsed, dict) else None
        ghc = producer.get("ghc") if isinstance(producer, dict) else None
        if ghc != args.ghc_version:
            return refuse(f"installed doc {rel} producer.ghc {ghc!r} != {args.ghc_version!r}")
        ordered.append((rel, digest))
    if failures:
        for failure in failures:
            print(f"{TOOL}: {failure}", file=sys.stderr)
        return refuse(f"{len(failures)} of {len(rows)} docs failed validation")
    record = {
        "schema": SCHEMA,
        "producer": {
            "frontend_sha256": args.producer_frontend_sha,
            "index_sha256": args.producer_index_sha,
        },
        "consumer": {"frontend_sha256": args.consumer_frontend_sha},
        "profile": {"ghc_version": args.ghc_version, "jstg_abi": args.jstg_abi},
        "docs": [{"path": rel, "sha256": digest} for rel, digest in ordered],
        "validation": {
            "tool": "jstg2",
            "result": "accepted",
            "docs_validated": len(ordered),
            "minted_utc": datetime.datetime.now(datetime.timezone.utc).strftime(
                "%Y-%m-%dT%H:%M:%SZ"
            ),
        },
    }
    body = (json.dumps(record, indent=1, sort_keys=True) + "\n").encode("utf-8")
    problem = grammar_problem(body)
    if problem is not None:
        return refuse(f"minted record fails strict validation: {problem}")
    out = Path(args.out)
    failure = _atomic_publish(out, body)
    if failure is not None:
        return refuse(failure)
    print(f"{TOOL}: wrote {out} ({len(ordered)} docs validated)")
    return 0


def validate(args: argparse.Namespace) -> int:
    try:
        raw = Path(args.validate).read_bytes()
    except OSError as exc:
        return refuse(f"record unreadable: {exc}")
    problem = grammar_problem(raw)
    if problem is not None:
        print(f"{TOOL}: INVALID {args.validate}: {problem}", file=sys.stderr)
        return 2
    print(f"{TOOL}: valid ({args.validate})")
    return 0


def audit(args: argparse.Namespace) -> int:
    record_path = Path(args.record)
    try:
        raw = record_path.read_bytes()
    except OSError as exc:
        return refuse(f"record unreadable: {exc}")
    problem = grammar_problem(raw)
    if problem is not None:
        return refuse(f"record fails strict validation: {problem}")
    record = json.loads(raw.decode("utf-8"))
    snapshot = Path(args.snapshot_dir)
    index_loaded = load_index(snapshot)
    if index_loaded is None:
        return refuse(f"snapshot index unreadable or wrong schema: {snapshot}")
    index, rows, index_path = index_loaded
    try:
        live_index_sha = sha256_file(index_path)
    except OSError as exc:
        return refuse(f"cannot hash snapshot index: {exc}")
    if live_index_sha != record["producer"]["index_sha256"]:
        return refuse(
            f"snapshot index bytes do not match the record producer index "
            f"(live {live_index_sha}, record {record['producer']['index_sha256']})"
        )
    profile = index.get("profile")
    assert isinstance(profile, dict)
    if profile.get("frontend_sha256") != record["producer"]["frontend_sha256"]:
        return refuse("index producer frontend does not match the record producer")
    index_rows = [
        (row.get("path"), row.get("sha256")) for row in rows if isinstance(row, dict)
    ]
    record_rows = [(row["path"], row["sha256"]) for row in record["docs"]]
    if index_rows != record_rows:
        return refuse("record docs do not equal the snapshot index rows in order")
    for label, path_arg, key in (
        ("producer frontend", args.producer_frontend, "frontend_sha256"),
        ("consumer frontend", args.consumer_frontend, "frontend_sha256"),
    ):
        candidate = Path(path_arg)
        if not candidate.is_file():
            return refuse(f"{label} binary is missing: {path_arg}")
        try:
            live = sha256_file(candidate)
        except OSError as exc:
            return refuse(f"cannot hash {label} binary: {exc}")
        want = record["producer" if label.startswith("producer") else "consumer"][key]
        if live != want:
            return refuse(
                f"{label} binary bytes do not match the record "
                f"(live {live}, record {want})"
            )
    print(
        f"{TOOL}: audit PASS ({len(record_rows)} docs, "
        f"index {live_index_sha[:12]}..., "
        f"producer {record['producer']['frontend_sha256'][:12]}..., "
        f"consumer {record['consumer']['frontend_sha256'][:12]}...)"
    )
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog=TOOL, description="Mint, validate, or audit bootlib.consumer.json (v1)."
    )
    parser.add_argument("--snapshot-dir", default=None)
    parser.add_argument("--producer-frontend", default=None)
    parser.add_argument("--producer-frontend-sha", default=None)
    parser.add_argument("--consumer-frontend", default=None)
    parser.add_argument("--consumer-frontend-sha", default=None)
    parser.add_argument("--producer-index-sha", default=None)
    parser.add_argument("--ghc-version", default=None)
    parser.add_argument("--jstg-abi", default=None)
    parser.add_argument("--out", default=None)
    parser.add_argument("--validate", default=None)
    parser.add_argument("--audit", action="store_true")
    parser.add_argument("--record", default=None)
    parser.add_argument("--reuse-receipt", default=None)
    parser.add_argument("--validator-home", default=None)
    return parser


def main(argv: list[str]) -> int:
    args = build_parser().parse_args(argv)
    if args.validate is not None:
        if (
            args.audit
            or args.snapshot_dir is not None
            or args.out is not None
            or args.reuse_receipt is not None
            or args.validator_home is not None
        ):
            return refuse("--validate takes no other flags")
        return validate(args)
    if args.audit:
        if (
            args.snapshot_dir is None
            or args.record is None
            or args.producer_frontend is None
            or args.consumer_frontend is None
        ):
            return refuse(
                "--audit requires --snapshot-dir, --record, "
                "--producer-frontend and --consumer-frontend"
            )
        if args.reuse_receipt is not None or args.validator_home is not None:
            return refuse("--audit takes no --reuse-receipt/--validator-home flags")
        return audit(args)
    missing = [
        flag
        for flag in (
            "snapshot_dir",
            "producer_frontend",
            "producer_frontend_sha",
            "consumer_frontend",
            "consumer_frontend_sha",
            "producer_index_sha",
            "ghc_version",
            "jstg_abi",
            "out",
        )
        if getattr(args, flag) is None
    ]
    if missing:
        return refuse(f"mint requires {missing}")
    if args.record is not None:
        return refuse("mint takes no --record flag")
    if args.validator_home is not None and args.reuse_receipt is None:
        return refuse("--validator-home requires --reuse-receipt")
    if args.reuse_receipt is not None:
        return mint_with_receipt(args)
    return mint(args)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
