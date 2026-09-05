#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Property tests over generated JSTG documents.

Seed 20260906, N=64 draws per property. With 0 failures the miss rate is
bounded at about 3/64 at 95%. N draws never establish zero.

Each property is a helper, and each CONTROL patches the real production
module and requires THAT SAME HELPER to fail. An earlier version of this
file computed its controls locally -- one compared `"0"*64` to itself,
another asserted a locally defined always_accept did not return REJECT --
so all of them stayed green no matter what canonical.py, cli.py or
features.py did. A control that does not touch the code it controls is
the defect this goal exists to remove, not evidence against it.
"""
from __future__ import annotations

import hashlib
import io
import random
import sys
import tempfile
import unittest
from contextlib import redirect_stdout, redirect_stderr
from pathlib import Path
from unittest import mock

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

import canonical  # noqa: E402
import cli  # noqa: E402
import features  # noqa: E402

SEED = 20260906
N = 64
RESERVED = (
    "safepoints", "casts", "ffi", "concurrency",
    "unboxed-shapes", "sized-numerics", "hierarchical-modules",
)


def _cli(argv: list[str]) -> tuple[int, str, str]:
    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        rc = cli.main(argv)
    return rc, out.getvalue(), err.getvalue()


def generate(rng: random.Random) -> canonical.Bundle:
    """A Bundle built from the canonical model, not a fixture."""
    nmod = rng.randint(1, 4)
    mods = [f"M{i}{rng.randint(0, 99)}" for i in range(nmod)]
    headers: list[tuple[str, str]] = [
        ("kind", "property"),
        ("scheme", "module.occ"),
        ("unit", "main"),
        ("modules", ",".join(mods)),
    ]
    if rng.random() < 0.5:
        headers.append((f"{features.OPTIONAL_PREFIX}k{rng.randint(0, 9)}", "v"))
    records: list[tuple[str, tuple[str, ...]]] = []
    for m in mods:
        records.append(("stg", (m, hashlib.sha256(m.encode()).hexdigest())))
        records.append(("export", (f"{m}.f{rng.randint(0, 9)}",)))
        records.append(("status", (m, "ACCEPT")))
    if len(mods) >= 2 and rng.random() < 0.5:
        records.append(("ref", (mods[0], f"{mods[1]}.f0")))
    return canonical.Bundle(features.MAGIC, tuple(headers), tuple(records))


class GeneratedDocumentProperties(unittest.TestCase):
    """Each property below is also the body a control runs under patch."""

    # ---------------------------------------------------------- properties
    def _roundtrip_property(self) -> None:
        rng = random.Random(SEED)
        for i in range(N):
            b = generate(rng)
            text = canonical.write(b)
            once = canonical.write(canonical.parse(text))
            self.assertEqual(once, text, f"seed={SEED} draw={i}")
            twice = canonical.write(canonical.parse(once))
            self.assertEqual(twice, once, f"seed={SEED} draw={i}")

    def _hash_property(self) -> None:
        rng = random.Random(SEED)
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)

            def h(text: str, name: str) -> str:
                p = d / name
                p.write_text(text, encoding="utf-8")
                rc, out, err = _cli(["hash", str(p)])
                self.assertEqual(rc, 0, err)
                return out.strip()

            for i in range(N):
                b = generate(rng)
                text = canonical.write(b)
                h0 = h(text, f"d{i}.txt")
                padded = "\n\n".join(text.splitlines()) + "\n\n"
                self.assertEqual(h0, h(padded, f"p{i}.txt"),
                                 f"padding changed the digest: seed={SEED} draw={i}")
                edited = canonical.write(canonical.with_extra_export(b, "Z.ghost"))
                self.assertNotEqual(h0, h(edited, f"e{i}.txt"),
                                    f"semantic edit missed: seed={SEED} draw={i}")

    def _requires_property(self) -> None:
        rng = random.Random(SEED)
        for i in range(N):
            b = generate(rng)
            feat = RESERVED[i % len(RESERVED)]
            v = features.check(features.with_header(b, "requires", feat))
            self.assertEqual(v.status, "REJECT", f"seed={SEED} draw={i} {feat}")
            self.assertIn(feat, v.reason)

    def test_parse_write_roundtrip_is_byte_stable_and_idempotent(self) -> None:
        self._roundtrip_property()

    def test_hash_is_padding_invariant_and_semantically_sensitive(self) -> None:
        self._hash_property()

    def test_unknown_required_feature_is_refused_on_every_draw(self) -> None:
        self._requires_property()

    # ------------------------------------------------------------ controls
    # Each patches the REAL module and requires the property above to fail.
    def test_control_a_lossy_writer_breaks_the_roundtrip_property(self) -> None:
        real = canonical.write

        def lossy(b):
            return real(canonical.Bundle(b.magic, b.headers, b.records[:-1])
                        if b.records else b)

        with mock.patch.object(canonical, "write", lossy):
            with self.assertRaises(AssertionError):
                self._roundtrip_property()

    def test_control_a_blank_sensitive_parser_breaks_hash_padding(self) -> None:
        """Through the shipped CLI: cli reads via canonical.parse."""
        real = canonical.parse

        def blank_sensitive(text):
            b = real(text)
            n = sum(1 for line in text.splitlines() if not line.strip())
            return canonical.Bundle(b.magic, b.headers,
                                    b.records + (("blank", (str(n),)),))

        with mock.patch.object(canonical, "parse", blank_sensitive):
            with self.assertRaises(AssertionError):
                self._hash_property()

    def test_control_a_constant_digest_misses_the_semantic_edit(self) -> None:
        with mock.patch.object(canonical, "write", lambda _b: "CONST\n"):
            with self.assertRaises(AssertionError):
                self._hash_property()

    def test_control_an_always_accept_features_check_misses_refusals(self) -> None:
        with mock.patch.object(
            features, "check",
            lambda _b: features.Verdict("ACCEPT", "mutated"),
        ):
            with self.assertRaises(AssertionError):
                self._requires_property()


if __name__ == "__main__":
    unittest.main()
