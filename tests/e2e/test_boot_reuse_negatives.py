# SPDX-License-Identifier: Apache-2.0
"""Adversarial negative/boundary regression tests for boot archive/receipt reuse.

Slice: tests ONLY (no driver, native-hs, or Makefile edits). Every case
drives the single exact reuse seam
``scripts/demo_bootlib_index._reuse_check_bytes`` (the same binding the
``reuse`` CLI and the ``ghc_jvm.check_receipt`` gate consume), plus the
gate fallback in ``scripts/ghc_jvm``. Each negative proves reuse REFUSES:
``(False, "receipt: STALE (<class>: ...)")`` -- never FRESH, never a
traceback, never a provenance-only accept (version strings that match
while bytes differ still refuse).

Original SIGXCPU failure evidence is preserved BY REFERENCE only (no log
copies): the Standalone fresh-Hello RESULT block in
``goals/0029-minimal-jdk-haskell-backend.md`` (lines ~1157-1171:
source-to-jar refused with compiler ProcExit152, supervisor
tool-terminal si_code2 si_status24 = SIGXCPU, Fresh Main.jar ABSENT)
plus lease ``state/leases/0029-native-accept-20261029.json`` and its
case logs. Nothing from those logs is duplicated here.

Coverage map (requirement -> test):
  tampered doc byte            -> test_tampered_doc_byte
  truncated archive            -> test_truncated_doc
  stale index sha              -> test_stale_index_sha
  unparseable index            -> test_index_unparseable
  zip inventory mismatch       -> test_index_inventory_mismatch,
                                  test_doc_order_swap
  swapped frontend             -> test_swapped_frontend
  wrong tool binding           -> test_frontend_no_arg,
                                  test_frontend_missing_file
  wrong schema                 -> test_wrong_schema
  wrong cap (binding key set)  -> test_validator_key_set_differs
  wrong validator binding      -> test_validator_hash_mismatch,
                                  test_validator_missing_file
  wrong profile binding        -> test_profile_drift
  missing receipt              -> test_empty_receipt_bytes,
                                  test_gate_missing_receipt
  missing manifest (index)     -> test_missing_index_file
  malformed receipt            -> test_garbage_receipt_bytes,
                                  test_non_bytes_receipt,
                                  test_malformed_docs_binding,
                                  test_malformed_doc_row,
                                  test_missing_receipt_key
  oversized receipt            -> test_oversized_receipt_refuses
  consumer-record stale bind   -> test_receipt_frontend_differs_from_profile,
                                  test_doc_order_swap
  gate fallback revalidates    -> test_gate_stale_receipt_reports_stale,
                                  test_gate_fallback_revalidates_truthfully
  gate fallback refuses        -> test_gate_fallback_refuses_bad_user_doc

Runnable as:  python3 -B tests/e2e/test_boot_reuse_negatives.py
No JVM, no GHC, no network. Subprocesses are this same interpreter
running the repo validator / reuse CLI only.
"""
from __future__ import annotations

import copy
import hashlib
import json
import shutil
import sys
import tempfile
import time
import unittest
from importlib import metadata as _md
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT))

import demo_bootlib_index as reuse  # noqa: E402
import ghc_jvm  # noqa: E402
import jsonschema  # noqa: E402  (already a seam dependency; mint binding only)
from jstg2 import canonical  # noqa: E402


def _lib_doc(module: str) -> dict:
    """Minimal JSTG the real validator accepts (mirrors the reuse suite)."""
    return {
        "bindings": [], "constructors": [], "externals": [], "format": "jstg",
        "interface": {"hash": "0" * 32, "imports": []},
        "module": {"name": module, "unit": "base"},
        "opt": "-O1", "opt_flags": [],
        "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "requires": [], "tycons": [], "version": "2.2-draft",
    }


def _sha_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


class Snapshot:
    """A self-minted valid snapshot: index + docs + frontend + receipt.

    The receipt is bound to live bytes (docs, frontend, validator files,
    interpreter) exactly as the production minter binds them; only the
    jsonschema leg is synthetic-but-shape-valid and pinned per test (the
    live closure walk is environment-dependent, see
    test_env_jsonschema_unavailable_fails_closed).
    """

    def __init__(self, tmp: Path) -> None:
        self.root = tmp
        self.docs_dir = tmp / "docs"
        self.docs_dir.mkdir(parents=True)
        self.doc_names = ("LibA.jstg.json", "LibB.jstg.json")
        for name in self.doc_names:
            (self.docs_dir / name).write_bytes(
                canonical.render(_lib_doc(module=name.split(".")[0])))
        self.frontend = tmp / "frontend"
        self.frontend.write_bytes(b"fake-frontend-binary-v1")
        self.frontend_sha = reuse._sha256(self.frontend)
        self.profile = {
            "ghc_version": "9.14",
            "ghc_src": "/nix/store/fake-src",
            "frontend": "/fake/install/frontend",
            "frontend_sha256": self.frontend_sha,
            "jstg_abi": "jstg-2.2-draft",
        }
        self.rows = [
            {"path": f"docs/{name}",
             "sha256": reuse._sha256(self.docs_dir / name)}
            for name in self.doc_names
        ]
        self.index_path = tmp / "bootlib.index.json"
        self.index_bytes = b""
        self.receipt: dict = {}
        self.js_binding = {
            "version": _md.version("jsonschema"),
            "module": reuse._abspath(jsonschema.__file__),
            "closure": [],
            "uninstalled": [],
        }
        self.remint()

    def remint(self) -> bytes:
        """Rewrite index + receipt from current rows/profile; return bytes."""
        index = {"schema": 1, "profile": self.profile, "docs": self.rows}
        self.index_bytes = (json.dumps(index, sort_keys=True) + "\n").encode()
        self.index_path.write_bytes(self.index_bytes)
        files = {}
        home = reuse.REPO_ROOT
        for module in reuse.VALIDATOR_MODULES:
            files[f"jstg2/{module}"] = reuse._sha256(home / "jstg2" / module)
        files[reuse.SCHEMA_REL] = reuse._sha256(home / reuse.SCHEMA_REL)
        self.receipt = {
            "schema": 1,
            "index_sha256": _sha_bytes(self.index_bytes),
            "profile": copy.deepcopy(self.profile),
            "frontend": {"path": self.profile["frontend"],
                         "sha256": self.frontend_sha},
            "docs": copy.deepcopy(self.rows),
            "validator": {"files": files},
            "interpreter": {"executable": reuse._abspath(sys.executable),
                            "version": sys.version},
            "jsonschema": copy.deepcopy(self.js_binding),
        }
        return self.receipt_bytes()

    def receipt_bytes(self) -> bytes:
        return (json.dumps(self.receipt, sort_keys=True) + "\n").encode()


def _copy_validator_home(dest: Path) -> Path:
    """A writable validator home with byte-identical validator files."""
    home = reuse.REPO_ROOT
    for rel in [f"jstg2/{m}" for m in reuse.VALIDATOR_MODULES] + [reuse.SCHEMA_REL]:
        target = dest / rel
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(home / rel, target)
    return dest


class ReuseSeamNegatives(unittest.TestCase):
    """Every mutation refuses at the exact-binding seam."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="reuse-neg-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.snap = Snapshot(self.tmp)
        self.real_gather = reuse._gather_jsonschema_binding
        pin = mock.patch.object(
            reuse, "_gather_jsonschema_binding",
            return_value=(copy.deepcopy(self.snap.js_binding), ""))
        pin.start()
        self.addCleanup(pin.stop)

    def check(self, receipt_bytes: bytes,
              index: Path | None = None,
              vhome: str | None = None,
              frontend: Path | None = None) -> tuple[bool, str]:
        return reuse._reuse_check_bytes(
            str(self.snap.index_path if index is None else index),
            receipt_bytes, vhome,
            str(self.snap.frontend if frontend is None else frontend))

    def assertStale(self, fresh: bool, line: str, cls: str) -> None:
        self.assertFalse(fresh, f"reuse ACCEPTED adversarial input: {line}")
        self.assertTrue(line.startswith(f"receipt: STALE ({cls}:"),
                        f"wrong refusal class, want {cls}: {line}")
        self.assertNotIn("FRESH", line)

    def test_fresh_control(self) -> None:
        fresh, line = self.check(self.snap.receipt_bytes())
        self.assertTrue(fresh, line)
        self.assertEqual(line, "receipt: FRESH (2 docs)")

    def test_tampered_doc_byte(self) -> None:
        victim = self.snap.docs_dir / "LibA.jstg.json"
        data = bytearray(victim.read_bytes())
        data[len(data) // 2] ^= 0x01
        victim.write_bytes(bytes(data))
        self.assertStale(*self.check(self.snap.receipt_bytes()), "docs")

    def test_truncated_doc(self) -> None:
        victim = self.snap.docs_dir / "LibB.jstg.json"
        victim.write_bytes(victim.read_bytes()[:-16])
        fresh, line = self.check(self.snap.receipt_bytes())
        self.assertStale(fresh, line, "docs")
        self.assertIn("hash mismatch", line)

    def test_missing_doc(self) -> None:
        (self.snap.docs_dir / "LibA.jstg.json").unlink()
        fresh, line = self.check(self.snap.receipt_bytes())
        self.assertStale(fresh, line, "docs")
        self.assertIn("missing", line)

    def test_stale_index_sha(self) -> None:
        with self.snap.index_path.open("ab") as handle:
            handle.write(b" ")
        self.assertStale(*self.check(self.snap.receipt_bytes()), "index")

    def test_index_unparseable(self) -> None:
        self.snap.index_path.write_bytes(b"{oops")
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["index_sha256"] = _sha_bytes(b"{oops")
        fresh, line = self.check(self._encode(receipt))
        self.assertStale(fresh, line, "index")
        self.assertIn("unparseable", line)

    def test_index_inventory_mismatch(self) -> None:
        original = self.snap.receipt_bytes()
        # The on-disk index gains a row the receipt never covered.
        self.snap.rows.append({"path": "docs/Ghost.jstg.json",
                               "sha256": "0" * 64})
        index = {"schema": 1, "profile": self.snap.profile,
                 "docs": self.snap.rows}
        self.snap.index_path.write_bytes(
            (json.dumps(index, sort_keys=True) + "\n").encode())
        fresh, line = self.check(original)
        self.assertFalse(fresh, f"inventory drift accepted: {line}")
        self.assertNotIn("FRESH", line)
        # Re-mint the sha so the inventory comparison itself is reached.
        receipt = json.loads(original.decode("utf-8"))
        receipt["index_sha256"] = _sha_bytes(
            self.snap.index_path.read_bytes())
        fresh, line = self.check(self._encode(receipt))
        self.assertStale(fresh, line, "docs")
        self.assertIn("differ from index", line)

    def test_doc_order_swap(self) -> None:
        # Consumer-record ordering binding: the same rows in a different
        # order are a different inventory and must refuse.
        original = self.snap.receipt_bytes()
        self.snap.rows.reverse()
        self.snap.remint()  # index sha now covers the swapped order.
        receipt = json.loads(original.decode("utf-8"))
        receipt["index_sha256"] = _sha_bytes(
            self.snap.index_path.read_bytes())
        fresh, line = self.check(self._encode(receipt))
        self.assertStale(fresh, line, "docs")
        self.assertIn("differ from index", line)

    def test_swapped_frontend(self) -> None:
        other = self.tmp / "frontend-v2"
        other.write_bytes(b"fake-frontend-binary-v2")
        self.assertStale(
            *self.check(self.snap.receipt_bytes(), frontend=other),
            "frontend")

    def test_frontend_no_arg(self) -> None:
        fresh, line = reuse._reuse_check_bytes(
            str(self.snap.index_path), self.snap.receipt_bytes(), None, None)
        self.assertStale(fresh, line, "frontend")
        self.assertIn("no frontend path given", line)

    def test_frontend_missing_file(self) -> None:
        missing = self.tmp / "no-frontend"
        fresh, line = self.check(self.snap.receipt_bytes(), frontend=missing)
        self.assertStale(fresh, line, "frontend")

    def test_wrong_schema(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["schema"] = 99
        self.assertStale(*self.check(self._encode(receipt)), "receipt")

    def test_missing_receipt_key(self) -> None:
        for key in reuse.RECEIPT_KEYS:
            with self.subTest(key=key):
                receipt = copy.deepcopy(self.snap.receipt)
                del receipt[key]
                fresh, line = self.check(self._encode(receipt))
                self.assertStale(fresh, line, "receipt")
                # "schema" is checked before key presence, so its absence
                # reports unknown schema; every other absence names the key.
                self.assertIn(
                    "unknown schema" if key == "schema" else "missing key",
                    line)

    def test_malformed_docs_binding(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["docs"] = {"LibA": "a" * 64}
        self.assertStale(*self.check(self._encode(receipt)), "receipt")

    def test_malformed_doc_row(self) -> None:
        bad = [{"path": "docs/LibA.jstg.json"}]  # sha256 absent
        self.snap.rows[:] = bad
        index = {"schema": 1, "profile": self.snap.profile, "docs": bad}
        self.snap.index_path.write_bytes(
            (json.dumps(index, sort_keys=True) + "\n").encode())
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["docs"] = bad
        receipt["index_sha256"] = _sha_bytes(
            self.snap.index_path.read_bytes())
        fresh, line = self.check(self._encode(receipt))
        self.assertStale(fresh, line, "docs")
        self.assertIn("malformed doc row", line)

    def test_receipt_frontend_differs_from_profile(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["frontend"] = {"path": self.snap.profile["frontend"],
                               "sha256": "0" * 64}
        self.assertStale(*self.check(self._encode(receipt)), "receipt")

    def test_profile_drift(self) -> None:
        self.snap.profile["jstg_abi"] = "jstg-9.9-evil"
        self.snap.remint()
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["profile"] = {"ghc_version": "9.14",
                              "ghc_src": "/nix/store/fake-src",
                              "frontend": "/fake/install/frontend",
                              "frontend_sha256": self.snap.frontend_sha,
                              "jstg_abi": "jstg-2.2-draft"}
        # receipt frontend binding must stay internally consistent so the
        # profile leg (not the receipt leg) is what fires.
        fresh, line = self.check(self._encode(receipt))
        self.assertStale(fresh, line, "profile")

    def test_validator_key_set_differs(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["validator"]["files"].pop(reuse.SCHEMA_REL)
        self.assertStale(*self.check(self._encode(receipt)), "validator")

    def test_validator_hash_mismatch(self) -> None:
        vhome = _copy_validator_home(self.tmp / "vhome-tampered")
        target = vhome / "jstg2" / "validate.py"
        target.write_bytes(target.read_bytes() + b"\n# evil\n")
        fresh, line = self.check(self.snap.receipt_bytes(),
                                 vhome=str(vhome))
        self.assertStale(fresh, line, "validator")
        self.assertIn("hash mismatch", line)

    def test_validator_missing_file(self) -> None:
        vhome = _copy_validator_home(self.tmp / "vhome-missing")
        (vhome / "jstg2" / "finding.py").unlink()
        fresh, line = self.check(self.snap.receipt_bytes(),
                                 vhome=str(vhome))
        self.assertStale(fresh, line, "validator")
        self.assertIn("missing", line)

    def test_interpreter_differs(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["interpreter"]["executable"] += ".other"
        self.assertStale(*self.check(self._encode(receipt)), "interpreter")

    def test_jsonschema_closure_differs(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["jsonschema"]["closure"].append(
            {"name": "evil", "version": "0", "origin": "/tmp/evil.py"})
        self.assertStale(*self.check(self._encode(receipt)), "jsonschema")

    def test_jsonschema_version_differs(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["jsonschema"]["version"] += ".evil"
        self.assertStale(*self.check(self._encode(receipt)), "jsonschema")

    def test_empty_receipt_bytes(self) -> None:
        self.assertStale(*self.check(b""), "receipt")

    def test_garbage_receipt_bytes(self) -> None:
        self.assertStale(*self.check(b"\x00\x01{{{not json"), "receipt")

    def test_non_bytes_receipt(self) -> None:
        fresh, line = reuse._reuse_check_bytes(
            str(self.snap.index_path), '{"schema": 1}', None,
            str(self.snap.frontend))  # type: ignore[arg-type]
        self.assertStale(fresh, line, "receipt")

    def test_oversized_receipt_refuses(self) -> None:
        receipt = copy.deepcopy(self.snap.receipt)
        receipt["docs"] = [{"path": f"docs/bulk{i:06d}.json",
                            "sha256": "0" * 64} for i in range(200000)]
        blob = self._encode(receipt)
        self.assertGreater(len(blob), 10 * 1024 * 1024)
        start = time.monotonic()
        fresh, line = self.check(blob)
        elapsed = time.monotonic() - start
        self.assertFalse(fresh, "oversized receipt ACCEPTED")
        self.assertNotIn("FRESH", line)
        self.assertLess(elapsed, 30.0, f"oversized receipt took {elapsed:.1f}s")

    def test_missing_index_file(self) -> None:
        missing = self.tmp / "no-index.json"
        fresh, line = self.check(self.snap.receipt_bytes(), index=missing)
        self.assertStale(fresh, line, "index")

    def test_env_jsonschema_unavailable_fails_closed(self) -> None:
        # WITHOUT the synthetic pin: whatever this machine's closure walk
        # reports, reuse must refuse (STALE) rather than raise or accept.
        # (On machines where the walk succeeds this leg is skipped: it
        # documents fail-closed behavior, not a fixed verdict.)
        with mock.patch.object(reuse, "_gather_jsonschema_binding",
                               self.real_gather):
            binding, reason = reuse._gather_jsonschema_binding()
            if binding is not None:
                self.skipTest("closure walk succeeds here; nothing to fail closed")
            fresh, line = self.check(self.snap.receipt_bytes())
        self.assertFalse(fresh, f"unboundable env ACCEPTED: {line}")
        self.assertIn("STALE", line)

    @staticmethod
    def _encode(receipt: dict) -> bytes:
        return (json.dumps(receipt, sort_keys=True) + "\n").encode()


class GateFallback(unittest.TestCase):
    """The driver gate falls back to full validation, truthfully."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="reuse-gate-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.snap = Snapshot(self.tmp)
        (self.tmp / "validator-pythonpath.txt").write_text("", encoding="utf-8")
        self.tools = {"bootlib_index": self.snap.index_path,
                      "validator_home": ROOT,
                      "validator_pythonpath":
                          self.tmp / "validator-pythonpath.txt",
                      "frontend": self.snap.frontend}
        self.lib_docs = [str(self.snap.docs_dir / n)
                         for n in self.snap.doc_names]
        self.user = self.tmp / "User.jstg.json"
        self.user.write_bytes(canonical.render(_lib_doc(module="User")))

    def receipt_file(self) -> Path:
        return self.snap.index_path.parent / "validation-receipt.json"

    def test_gate_missing_receipt(self) -> None:
        fresh, line = ghc_jvm.check_receipt(self.tools)
        self.assertFalse(fresh)
        self.assertEqual(line, "no receipt")

    def test_gate_stale_receipt_reports_stale(self) -> None:
        # Receipt minted over the ORIGINAL bytes; only the profile and
        # version strings stay identical while one doc byte changes, so a
        # FRESH verdict here would prove provenance-only acceptance.
        self.receipt_file().write_bytes(self.snap.receipt_bytes())
        victim = self.snap.docs_dir / "LibA.jstg.json"
        data = bytearray(victim.read_bytes())
        data[0] ^= 0x01
        victim.write_bytes(bytes(data))
        fresh, line = ghc_jvm.check_receipt(self.tools)
        self.assertFalse(fresh, f"gate ACCEPTED tampered lib: {line}")
        self.assertTrue(line.startswith("receipt: STALE (docs:"),
                        f"wrong gate verdict: {line}")

    def test_gate_fallback_revalidates_truthfully(self) -> None:
        # Garbage receipt forces full validation; valid lib+user docs pass.
        self.receipt_file().write_text("not json\n", encoding="utf-8")
        rc = ghc_jvm.validate_docs(self.tools, self.lib_docs,
                                   [str(self.user)], 120.0,
                                   lambda p: None, lambda p: None)
        self.assertEqual(rc, 0)

    def test_gate_fallback_refuses_bad_user_doc(self) -> None:
        self.receipt_file().write_text("not json\n", encoding="utf-8")
        bad = self.tmp / "Bad.jstg.json"
        bad.write_bytes(b"{this is not jstg}\n")
        rc = ghc_jvm.validate_docs(self.tools, self.lib_docs, [str(bad)],
                                   120.0, lambda p: None, lambda p: None)
        self.assertEqual(rc, 3)


if __name__ == "__main__":
    unittest.main()
