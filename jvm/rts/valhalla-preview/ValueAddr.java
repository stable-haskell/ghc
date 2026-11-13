// SPDX-License-Identifier: Apache-2.0
// W15-4 Project Valhalla carrier prototype (TODO line 38, item 3).
//
// `value class` twin of IdentityAddr: a candidate carrier for the 2-lane
// `(Object owner, long offset)` Addr# passing convention (ADR 0012 §3).
// Compiles ONLY on a JEP-401-enabled JDK (Valhalla early-access, NOT
// standard JDK 25: `javac --release 25 --enable-preview`). Never part of
// the RTS build (this directory is outside `jvm/rts/src`); the Wave 15
// harness compiles it conditionally after a live `javac` probe.
public value class ValueAddr {
  public final Object owner;
  public final long offset;

  public ValueAddr(Object owner, long offset) {
    this.owner = owner;
    this.offset = offset;
  }

  public static ValueAddr box(Object owner, long offset) {
    return new ValueAddr(owner, offset);
  }

  public long offset() {
    return offset;
  }

  public Object owner() {
    return owner;
  }

  public ValueAddr bump(long delta) {
    return new ValueAddr(owner, offset + delta);
  }
}
