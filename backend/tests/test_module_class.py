#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""HIGH-2: one class per module, every block a method.

names.py fixes class = ghcjvm.p{profile}.{module}. Emitting one class
per block made two bindings of C1Prim two definitions of the same
binary name, which is LinkageError. The module is the class; the
bindings are methods.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
sys.path.insert(0, str(BACKEND))

from emit.emit import (  # noqa: E402
    METHODS_COUNT_MAX,
    Refusal,
    check_method_count,
    classfile_dir,
    compile_skeleton,
    emit_block,
    emit_class,
)
from lowering.ir import App, Binding, Block, OpReturn, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402
from naming.names import name_entity  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")


def _add() -> Binding:
    return Binding(
        identity="C1Prim.addPrim",
        slots=("a", "b"),
        body=App("+#", (SlotRef("a"), SlotRef("b"))),
    )


def _mki() -> Binding:
    return Binding(
        identity="C1Prim.mkI",
        slots=("n",),
        body=App("I#", (SlotRef("n"),)),
    )


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= line in {stdout!r}")


class ModuleClassTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-mod-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def _launch(self, data: bytes, binary: str, member: str, extra: list[str]):
        dest = self.work / "mod.class"
        dest.write_bytes(data)
        return subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                *extra,
            ],
            capture_output=True, text=True,
        )

    def test_two_bindings_share_a_class_name(self) -> None:
        """The naming claim that made class-per-block a LinkageError."""
        a = name_entity("C1Prim.addPrim", FROZEN)
        b = name_entity("C1Prim.mkI", FROZEN)
        self.assertEqual(a.class_name, b.class_name)
        self.assertNotEqual(a.member_name, b.member_name)

    def test_two_bindings_of_one_module_load_and_both_run(self) -> None:
        add_b = lower(_add(), FROZEN)
        mki_b = lower(_mki(), FROZEN)
        data, binary, members = emit_class((add_b, mki_b), self.work / "both", self.cp)
        self.assertEqual(binary, name_entity("C1Prim.addPrim", FROZEN).class_name)
        self.assertEqual(len(members), 2)
        self.assertEqual(members[0], name_entity("C1Prim.addPrim", FROZEN).member_name)
        self.assertEqual(members[1], name_entity("C1Prim.mkI", FROZEN).member_name)

        r_add = self._launch(
            data, binary, members[0],
            ["--set-long", "0=1", "--set-long", "1=2"],
        )
        self.assertEqual(r_add.returncode, 0, r_add.stderr + r_add.stdout)
        self.assertEqual(_field(r_add.stdout, "values"), "3")

        r_mki = self._launch(
            data, binary, members[1],
            ["--set-long", "0=42"],
        )
        self.assertEqual(r_mki.returncode, 0, r_mki.stderr + r_mki.stdout)
        self.assertEqual(_field(r_mki.stdout, "ovalues"), "I:42")

    def test_two_separately_emitted_classes_of_one_module_cannot_both_define(self) -> None:
        """Control: class-per-block is LinkageError in one loader."""
        d1, n1, _m1 = emit_block(lower(_add(), FROZEN), self.work / "sep-a", self.cp)
        d2, n2, _m2 = emit_block(lower(_mki(), FROZEN), self.work / "sep-b", self.cp)
        self.assertEqual(n1, n2)
        self.assertNotEqual(d1, d2)
        src = self.work / "DefineTwice.java"
        src.write_text(
            """
package ghcjvm.plant;
import ghcjvm.runtime.Loader;
import java.nio.file.Files;
import java.nio.file.Path;
public final class DefineTwice {
  public static void main(String[] args) throws Exception {
    byte[] a = Files.readAllBytes(Path.of(args[0]));
    byte[] b = Files.readAllBytes(Path.of(args[1]));
    Loader loader = new Loader();
    loader.define(args[2], a);
    try {
      loader.define(args[2], b);
      System.out.println("defined-twice=1");
    } catch (LinkageError e) {
      System.out.println("linkage=" + e.getClass().getSimpleName());
    }
  }
}
""",
            encoding="utf-8",
        )
        r = subprocess.run(
            [os.environ.get("JAVAC", "javac"), "--release", "25", "-cp", str(self.cp),
             "-d", str(self.cp), str(src)],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr)
        f1 = self.work / "a.class"
        f2 = self.work / "b.class"
        f1.write_bytes(d1)
        f2.write_bytes(d2)
        r = subprocess.run(
            [
                JAVA, "-cp", str(self.cp), "ghcjvm.plant.DefineTwice",
                str(f1), str(f2), n1,
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("linkage=LinkageError", r.stdout)
        self.assertNotIn("defined-twice=1", r.stdout)

    def test_distinct_modules_are_refused_as_one_class(self) -> None:
        add_b = lower(_add(), FROZEN)
        swap = lower(
            Binding(
                identity="C5Unar.swapTup",
                source_arity=1,
                slots=("us0", "us1"),
                body=App("(#,#)", (SlotRef("us0"), SlotRef("us1"))),
            ),
            FROZEN,
        )
        with self.assertRaises(Refusal) as ctx:
            emit_class((add_b, swap), self.work / "mix", self.cp)
        self.assertIn("distinct modules", str(ctx.exception))

    def test_unknown_continue_target_is_refused(self) -> None:
        """M5: continue must name a member of this class, not a lazy NoSuchMethodError."""
        add_b = lower(_add(), FROZEN)
        with self.assertRaises(Refusal) as ctx:
            emit_class(
                (add_b,),
                self.work / "badcont",
                self.cp,
                continues=("noSuchMethod$s9",),
            )
        self.assertIn("noSuchMethod$s9", str(ctx.exception))
        self.assertIn("continue", str(ctx.exception).lower())

    def test_xml_then_XML_does_not_overwrite_a_classfile(self) -> None:
        """HIGH-1: emit_class refuses a target path that already holds other bytes."""
        xml = lower(
            Binding(
                identity="Xml.render",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        XML = lower(
            Binding(
                identity="XML.render",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        work = self.work / "casefold"
        data_xml, _binary_xml, _ = emit_class((xml,), work, self.cp)
        # Plant Xml's bytes at XML's package path. On APFS those paths
        # are one inode; on a case-sensitive volume they are still the
        # target emit_class would write.
        planted = classfile_dir(work, name_entity("XML.render", FROZEN).class_name)
        planted.parent.mkdir(parents=True, exist_ok=True)
        planted.write_bytes(data_xml)
        with self.assertRaises(Refusal) as ctx:
            emit_class((XML,), work, self.cp)
        self.assertIn("overwrite", str(ctx.exception).lower())
        self.assertEqual(planted.read_bytes(), data_xml)

    def test_methods_count_u2_is_an_exact_bound(self) -> None:
        """HIGH-2: 65536 members refuse; 65535 admit. Full emit is not exercised."""
        self.assertEqual(METHODS_COUNT_MAX, 65535)
        check_method_count(METHODS_COUNT_MAX)
        with self.assertRaises(Refusal) as ctx:
            check_method_count(METHODS_COUNT_MAX + 1)
        msg = str(ctx.exception)
        self.assertIn("65536", msg)
        self.assertIn("65535", msg)
        blocks = []
        for i in range(METHODS_COUNT_MAX + 1):
            ident = f"C1Prim.f{i}"
            named = name_entity(ident, FROZEN)
            blocks.append(
                Block(
                    identity=ident,
                    name=named.qualified,
                    params=(),
                    body=(OpReturn(()),),
                )
            )
        with self.assertRaises(Refusal) as ctx:
            emit_class(tuple(blocks), self.work / "u2", self.cp)
        self.assertIn("65536", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
