// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * P0 JVM CAS hashing and condy perf slice (B3) acceptance.
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: this check pins that
 * the per-node SHA-256 / SCC hashing and CAS condy emission paths allocate
 * nothing per node while every content address stays byte-identical and
 * every store read still fails closed on corruption.
 *
 * <p>Leg classes (INV-QUAL-007 triad):
 *
 * <ul>
 *   <li>{@code b3-refl-*}: the optimized shapes behave exactly like the
 *       pre-B3 forms (byte-compare key order, ASCII mixing, tick scan,
 *       request-line split, literal parse, escaper, digest adoption).</li>
 *   <li>{@code b3-pos-*}: hash determinism, alpha/declaration-order
 *       independence, canonical re-hash, tick stripping, TyCon hashing,
 *       binder-scoped cost-center ids, store and sidecar round-trips,
 *       partition determinism, evaluation smoke, and a VEC-rep binder.</li>
 *   <li>{@code b3-neg-*}: corrupt envelopes, manifests, deps, sidecars, bad
 *       hashes and artifact names, and interpreter misuse all fail closed
 *       with no silent success.</li>
 *   <li>{@code b3-timing-*}: hashing throughput metrics (informational; no
 *       threshold, so no flake across JVM modes).</li>
 * </ul>
 *
 * <p>Usage: run with no arguments. Any argument is refused with exit 2.
 */
public final class PerfCasHashB3Check {
  private PerfCasHashB3Check() {}

  static int checks;
  static int failures;

  static void check(boolean cond, String name) {
    checks++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  // ------------------------------------------------------------- fixtures

  static String keyOf(Map<String, Object> m) {
    return ghcjvm.rts.Json.render(new TreeMap<>(m));
  }

  static Jstg.Ident top(String module, String name, int ord) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "binding");
    m.put("unit", "u");
    m.put("module", module);
    m.put("ns", "v");
    m.put("name", name);
    if (ord >= 0) {
      m.put("ord", ord);
    }
    return new Jstg.Ident(keyOf(m), "binding", "u", module, "v", name, null, ord);
  }

  static Jstg.Ident local(String name, int ord) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "binding");
    m.put("ns", "v");
    m.put("name", name);
    if (ord >= 0) {
      m.put("ord", ord);
    }
    return new Jstg.Ident(keyOf(m), "binding", null, null, "v", name, null, ord);
  }

  static Jstg.Ident con(String module, String name) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "constructor");
    m.put("unit", "u");
    m.put("module", module);
    m.put("ns", "d");
    m.put("name", name);
    return new Jstg.Ident(keyOf(m), "constructor", "u", module, "d", name, null, -1);
  }

  static Jstg.Ident tycon(String module, String name) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "tycon");
    m.put("unit", "u");
    m.put("module", module);
    m.put("ns", "t");
    m.put("name", name);
    return new Jstg.Ident(keyOf(m), "tycon", "u", module, "t", name, null, -1);
  }

  static Jstg.Lit numLit(String value) {
    return new Jstg.Lit("number", "int", value, null, null, null, null, null);
  }

  static Jstg.OpE primop(String name, Jstg.Arg a, Jstg.Arg b) {
    return new Jstg.OpE(new Jstg.Op("primop", name, null, null, null, null, null),
        List.of(a, b), List.of(Jstg.Rep.INT), null);
  }

  static Jstg.Bind intBinop(String module, String name, int ord, String op, String l, String r) {
    Jstg.Ident id = top(module, name, ord);
    Jstg.Ident a = local(name + "_a", ord * 2);
    Jstg.Ident b = local(name + "_b", ord * 2 + 1);
    return new Jstg.Bind(new Jstg.Binder(id, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(a, List.of(Jstg.Rep.INT), false),
                new Jstg.Binder(b, List.of(Jstg.Rep.INT), false)),
            primop(op, new Jstg.VarArg(a), new Jstg.VarArg(b)),
            List.of(Jstg.Rep.INT), false));
  }

  /**
   * Small multi-SCC document: {@code add} (nonrec), {@code answer} (calls
   * {@code add}), {@code even}/{@code odd} (two-member mutual SCC), and a
   * pair ADT with {@code mkPair}/{@code fst} exercising constructor and
   * type-constructor hashing.
   */
  static Jstg.Doc hashDoc(String module) {
    Jstg.Bind bAdd = intBinop(module, "add", 0, "+#", "add_a", "add_b");
    Jstg.Ident add = top(module, "add", 0);
    Jstg.Ident answer = top(module, "answer", 1);
    Jstg.Bind bAnswer = new Jstg.Bind(new Jstg.Binder(answer, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.App(add, List.of(new Jstg.LitArg(numLit("40")),
                new Jstg.LitArg(numLit("2")))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident even = top(module, "even", 2);
    Jstg.Ident odd = top(module, "odd", 3);
    Jstg.Ident n1 = local("n1", 4);
    Jstg.Ident n2 = local("n2", 5);
    Jstg.Bind bEven = new Jstg.Bind(new Jstg.Binder(even, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(n1, List.of(Jstg.Rep.INT), false)),
            new Jstg.App(odd, List.of(new Jstg.VarArg(n1))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Bind bOdd = new Jstg.Bind(new Jstg.Binder(odd, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(n2, List.of(Jstg.Rep.INT), false)),
            new Jstg.App(even, List.of(new Jstg.VarArg(n2))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident pairCon = con(module, "(,)");
    Jstg.Ident pairTy = tycon(module, "(,)");
    Jstg.Ident mkPair = top(module, "mkPair", 6);
    Jstg.Ident p = local("p", 7);
    Jstg.Ident q = local("q", 8);
    Jstg.Bind bMk = new Jstg.Bind(new Jstg.Binder(mkPair, List.of(Jstg.Rep.LIFTED), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(p, List.of(Jstg.Rep.INT), false),
                new Jstg.Binder(q, List.of(Jstg.Rep.INT), false)),
            new Jstg.ConE(pairCon, List.of(new Jstg.VarArg(p), new Jstg.VarArg(q)),
                List.of(List.of(Jstg.Rep.INT), List.of(Jstg.Rep.INT))),
            List.of(Jstg.Rep.LIFTED), false));
    Jstg.Ident fst = top(module, "fst", 9);
    Jstg.Ident t = local("t", 10);
    Jstg.Ident wild = local("wild2", 11);
    Jstg.Ident x = local("x", 12);
    Jstg.Ident y = local("y", 13);
    Jstg.Bind bFst = new Jstg.Bind(new Jstg.Binder(fst, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(t, List.of(Jstg.Rep.LIFTED), false)),
            new Jstg.CaseE(new Jstg.App(t, List.of()),
                new Jstg.Binder(wild, List.of(Jstg.Rep.LIFTED), false),
                new Jstg.AltType("alg", 2, pairTy, Jstg.Rep.LIFTED),
                List.of(new Jstg.Alt("data", pairCon, null,
                    List.of(new Jstg.Binder(x, List.of(Jstg.Rep.INT), false),
                        new Jstg.Binder(y, List.of(Jstg.Rep.INT), false)),
                    new Jstg.App(x, List.of())))),
            List.of(Jstg.Rep.INT), false));
    return new Jstg.Doc("u", module, List.of(),
        List.of(new Jstg.BindGroup(false, List.of(bAdd)),
            new Jstg.BindGroup(false, List.of(bAnswer)),
            new Jstg.BindGroup(true, List.of(bEven, bOdd)),
            new Jstg.BindGroup(false, List.of(bMk)),
            new Jstg.BindGroup(false, List.of(bFst))),
        Map.of(pairCon.key(),
            new Jstg.Constructor(pairCon, pairTy, 1, 2,
                List.of(Jstg.Rep.INT, Jstg.Rep.INT), null)),
        Map.of(pairTy.key(), new Jstg.TyConEntry(pairTy, List.of(pairCon), List.of(1))),
        Map.of(), new Jstg.Interface("0", Map.of()));
  }

  /**
   * Alpha/declaration-order twin of {@link #hashDoc}: binders bundled in one
   * reversed recursive group with every local renamed. Must hash identically.
   */
  static Jstg.Doc shuffledDoc(String module) {
    Jstg.Bind bAdd = intBinop(module, "add", 0, "+#", "zz_a", "zz_b");
    Jstg.Ident add = top(module, "add", 0);
    Jstg.Ident answer = top(module, "answer", 1);
    Jstg.Bind bAnswer = new Jstg.Bind(new Jstg.Binder(answer, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.App(add, List.of(new Jstg.LitArg(numLit("40")),
                new Jstg.LitArg(numLit("2")))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident even = top(module, "even", 2);
    Jstg.Ident odd = top(module, "odd", 3);
    Jstg.Ident m1 = local("m1", 40);
    Jstg.Ident m2 = local("m2", 41);
    Jstg.Bind bEven = new Jstg.Bind(new Jstg.Binder(even, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(m1, List.of(Jstg.Rep.INT), false)),
            new Jstg.App(odd, List.of(new Jstg.VarArg(m1))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Bind bOdd = new Jstg.Bind(new Jstg.Binder(odd, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(m2, List.of(Jstg.Rep.INT), false)),
            new Jstg.App(even, List.of(new Jstg.VarArg(m2))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident pairCon = con(module, "(,)");
    Jstg.Ident pairTy = tycon(module, "(,)");
    Jstg.Ident mkPair = top(module, "mkPair", 6);
    Jstg.Ident pp = local("pp", 42);
    Jstg.Ident qq = local("qq", 43);
    Jstg.Bind bMk = new Jstg.Bind(new Jstg.Binder(mkPair, List.of(Jstg.Rep.LIFTED), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(pp, List.of(Jstg.Rep.INT), false),
                new Jstg.Binder(qq, List.of(Jstg.Rep.INT), false)),
            new Jstg.ConE(pairCon, List.of(new Jstg.VarArg(pp), new Jstg.VarArg(qq)),
                List.of(List.of(Jstg.Rep.INT), List.of(Jstg.Rep.INT))),
            List.of(Jstg.Rep.LIFTED), false));
    Jstg.Ident fst = top(module, "fst", 9);
    Jstg.Ident tt = local("tt", 44);
    Jstg.Ident ww = local("ww", 45);
    Jstg.Ident xx = local("xx", 46);
    Jstg.Ident yy = local("yy", 47);
    Jstg.Bind bFst = new Jstg.Bind(new Jstg.Binder(fst, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(tt, List.of(Jstg.Rep.LIFTED), false)),
            new Jstg.CaseE(new Jstg.App(tt, List.of()),
                new Jstg.Binder(ww, List.of(Jstg.Rep.LIFTED), false),
                new Jstg.AltType("alg", 2, pairTy, Jstg.Rep.LIFTED),
                List.of(new Jstg.Alt("data", pairCon, null,
                    List.of(new Jstg.Binder(xx, List.of(Jstg.Rep.INT), false),
                        new Jstg.Binder(yy, List.of(Jstg.Rep.INT), false)),
                    new Jstg.App(xx, List.of())))),
            List.of(Jstg.Rep.INT), false));
    // Reversed declaration order in one recursive group: minimal-SCC
    // partitioning must still recover the same components.
    return new Jstg.Doc("u", module, List.of(),
        List.of(new Jstg.BindGroup(true, List.of(bFst, bMk, bOdd, bEven, bAnswer, bAdd))),
        Map.of(pairCon.key(),
            new Jstg.Constructor(pairCon, pairTy, 1, 2,
                List.of(Jstg.Rep.INT, Jstg.Rep.INT), null)),
        Map.of(pairTy.key(), new Jstg.TyConEntry(pairTy, List.of(pairCon), List.of(1))),
        Map.of(), new Jstg.Interface("0", Map.of()));
  }

  /**
   * Wraps {@code body} in a source tick carrying {@code payload}. Source
   * ticks are stripped by hashing (spans go to the sidecar); only the
   * payload differs between variants.
   */
  static Jstg.Expr ticked(Jstg.Expr body, String payload) {
    return new Jstg.TickE("source " + payload, body);
  }

  static Jstg.Doc tickedVariant(Jstg.Doc plain, String payload) {
    List<Jstg.Item> tickedItems = new ArrayList<>();
    for (Jstg.Item item : plain.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        List<Jstg.Bind> binds = new ArrayList<>(g.binds().size());
        for (Jstg.Bind b : g.binds()) {
          if (b.rhs() instanceof Jstg.Closure c) {
            binds.add(new Jstg.Bind(b.binder(),
                new Jstg.Closure(c.update(), c.ccs(), c.free(), c.args(),
                    ticked(c.body(), payload), c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        tickedItems.add(new Jstg.BindGroup(g.rec(), binds));
      } else {
        tickedItems.add(item);
      }
    }
    return new Jstg.Doc(plain.unit(), plain.module(), plain.requires(), tickedItems,
        plain.constructors(), plain.tycons(), plain.externals(), plain.iface());
  }

  // ------------------------------------------------------------- refl legs

  static int oldCompare(String a, String b) {
    return Arrays.compareUnsigned(a.getBytes(StandardCharsets.UTF_8),
        b.getBytes(StandardCharsets.UTF_8));
  }

  static void reflCompareKeys() {
    String[] words = {"", "a", "add", "answer", "even", "odd", "add5",
        "z", "aa", "A", "0", "_x", "caf\u00e9", "\u4e2d\u6587", "a\u00e9b",
        "a\ud800b", "\ud800", "\udc00", "x\ud800y", "e\ud834\udd1eF"};
    boolean ok = true;
    for (String a : words) {
      for (String b : words) {
        int want = oldCompare(a, b);
        int got = MstgSccHasher.compareKeys(a, b);
        if (Integer.signum(want) != Integer.signum(got)) {
          ok = false;
        }
      }
    }
    // Antisymmetry and reflexivity on the same battery.
    for (String a : words) {
      if (MstgSccHasher.compareKeys(a, a) != 0) {
        ok = false;
      }
      for (String b : words) {
        if (Integer.signum(MstgSccHasher.compareKeys(a, b))
            != -Integer.signum(MstgSccHasher.compareKeys(b, a))) {
          ok = false;
        }
      }
    }
    check(ok, "b3-refl-compare-keys");
  }

  static void reflMixAscii() {
    String[] words = {"INT", "LIFTED", "vec:2:int", "", "caf\u00e9", "a\ud800b"};
    boolean ok = true;
    for (String w : words) {
      Hash256.Hasher a = Hash256.newHasher("CAS-NODE-v1");
      a.mixBytes(w.getBytes(StandardCharsets.US_ASCII));
      Hash256.Hasher b = Hash256.newHasher("CAS-NODE-v1");
      b.mixAscii(w);
      if (!Arrays.equals(a.byteStream(), b.byteStream())) {
        ok = false;
      }
    }
    check(ok, "b3-refl-mix-ascii");
  }

  static void reflTickScan() {
    // Accepted forms with exact expected spans.
    record TickCase(String tick, SymbolSidecar.SourceSpan want) {}
    List<TickCase> cases = List.of(
        new TickCase("source F.hs:1:2:3:4",
            new SymbolSidecar.SourceSpan("F.hs", 1, 2, 3, 4, "")),
        new TickCase("source F.hs:1:2:3:4:lbl",
            new SymbolSidecar.SourceSpan("F.hs", 1, 2, 3, 4, "lbl")),
        new TickCase("source F.hs:1:2-3:4",
            new SymbolSidecar.SourceSpan("F.hs", 1, 2, 3, 4, "")),
        new TickCase("source F.hs:1:2-3:4:a:b:c",
            new SymbolSidecar.SourceSpan("F.hs", 1, 2, 3, 4, "a:b:c")),
        new TickCase("source   F.hs:1:2:3:4:x:y  ",
            new SymbolSidecar.SourceSpan("F.hs", 1, 2, 3, 4, "x:y")),
        // Integer.parseInt accepts non-ASCII decimal digits; the scan matches.
        new TickCase("source F.hs:١٢:2:3:4",
            new SymbolSidecar.SourceSpan("F.hs", 12, 2, 3, 4, "")));
    boolean ok = true;
    for (TickCase c : cases) {
      SymbolSidecar.SourceSpan got = SymbolSidecar.parseSourceTick(c.tick());
      if (!c.want().equals(got)) {
        ok = false;
      }
    }
    // Malformed or non-source ticks are refused.
    String[] bad = {null, "", "prof cc", "source", "source   ", "source F.hs",
        "source F.hs:1", "source F.hs:1:2", "source F.hs:1:2:3", "source :1:2:3:4",
        "source F.hs:x:2:3:4", "source F.hs:1:2:3:x", "source F.hs:-1:2:3:4",
        "source F.hs:1:-2:3:4", "source F.hs:1:2-:3:4", "source F.hs:1:2-3",
        "source F.hs:1:2-:4", "source F.hs:1:-3:4", "source F.hs:1:2--3:4",
        "source F.hs:1:2-3-4:5", "source F.hs:1:2:3", "source F.hs:+:2:3:4",
        "source F.hs:99999999999999999999:2:3:4"};
    for (String t : bad) {
      if (SymbolSidecar.parseSourceTick(t) != null) {
        ok = false;
      }
    }
    check(ok, "b3-refl-tick-scan");
  }

  static void reflSplitLine() {
    String[] lines = {"a", "a b c", "  a   b\tc  ", "x\ty\fz\ru", "0 1 22 333",
        "doc.jstg.json target 1 2 3"};
    boolean ok = true;
    for (String line : lines) {
      String trimmed = line.trim();
      if (trimmed.isEmpty()) {
        continue;
      }
      String[] want = trimmed.split("\\s+");
      String[] got = CasHotEvalWorker.splitRequestLine(trimmed);
      if (!Arrays.equals(want, got)) {
        ok = false;
      }
    }
    check(ok, "b3-refl-split-line");
  }

  static void reflParseLit() {
    String[] vals = {"0", "42", "-7", "+8", "007", " 12 ", "\t-3\n",
        "9223372036854775807", "-9223372036854775808", "18446744073709551615"};
    boolean ok = true;
    for (String v : vals) {
      boolean wantOk;
      long want = 0;
      try {
        want = Long.parseLong(v.trim());
        wantOk = true;
      } catch (NumberFormatException | NullPointerException e) {
        wantOk = false;
      }
      boolean gotOk;
      long got = 0;
      try {
        got = CasHotEvalWorker.parseLitLong(v);
        gotOk = true;
      } catch (NumberFormatException | NullPointerException e) {
        gotOk = false;
      }
      if (wantOk != gotOk || (wantOk && want != got)) {
        ok = false;
      }
    }
    // Empty and blank refuse on both paths.
    for (String v : new String[] {"", "   "}) {
      try {
        CasHotEvalWorker.parseLitLong(v);
        ok = false;
      } catch (NumberFormatException e) {
        // expected
      }
    }
    check(ok, "b3-refl-parse-lit");
  }

  static void reflEscape() {
    // Control characters render as \\u00XX (lowercase hex), like %04x.
    StringBuilder in = new StringBuilder();
    for (int c = 0; c < 0x20; c++) {
      if (c != '"' && c != '\\' && c != '\n' && c != '\r' && c != '\t') {
        in.append((char) c);
      }
    }
    StringBuilder want = new StringBuilder();
    for (int c = 0; c < 0x20; c++) {
      if (c != '"' && c != '\\' && c != '\n' && c != '\r' && c != '\t') {
        want.append(String.format("\\u%04x", c));
      }
    }
    boolean ok = CasCondyEmitter.escape(in.toString()).equals(want.toString());
    check(ok && CasCondyEmitter.escape("a\"b\\c\nd\re\tf g").equals("a\\\"b\\\\c\\nd\\re\\tf g"),
        "b3-refl-escape");
  }

  static void reflAdopt() {
    byte[] raw = new byte[32];
    for (int i = 0; i < 32; i++) {
      raw[i] = (byte) i;
    }
    Hash256 a = Hash256.adopt(raw);
    boolean ok = a.bytesNoCopy() == raw && Arrays.equals(a.bytes(), raw);
    byte[] copy = a.bytes();
    copy[0] = (byte) 0xFF;
    ok = ok && a.bytes()[0] == 0;
    check(ok, "b3-refl-adopt");
  }

  // ------------------------------------------------------------- positive legs

  static String identKey(Jstg.Doc doc, String module, String name) {
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          Jstg.Ident id = b.binder().id();
          if (module.equals(id.module()) && name.equals(id.name())) {
            return id.key();
          }
        }
      }
    }
    throw new IllegalStateException("no binding " + module + "." + name);
  }

  static void posDeterminism() {
    MstgSccHasher.Result r1 = MstgSccHasher.hashDoc(hashDoc("M"));
    MstgSccHasher.Result r2 = MstgSccHasher.hashDoc(hashDoc("M"));
    boolean ok = r1.addresses().equals(r2.addresses());
    for (Map.Entry<Hash256, List<String>> e : r1.sccMembers().entrySet()) {
      List<String> other = r2.sccMembers().get(e.getKey());
      byte[] c1 = r1.canonicalBytes(e.getKey());
      byte[] c2 = r2.canonicalBytes(e.getKey());
      ok = ok && other != null && other.equals(e.getValue()) && Arrays.equals(c1, c2);
    }
    check(ok, "b3-pos-hash-deterministic");
  }

  static void posAlphaDeclIndependent() {
    MstgSccHasher.Result a = MstgSccHasher.hashDoc(hashDoc("M"));
    MstgSccHasher.Result b = MstgSccHasher.hashDoc(shuffledDoc("M"));
    boolean ok = a.addresses().keySet().equals(b.addresses().keySet());
    for (String key : a.addresses().keySet()) {
      Hash256 ha = a.addressOf(key).sccHash();
      Hash256 hb = b.addressOf(key).sccHash();
      ok = ok && ha.equals(hb)
          && a.addressOf(key).projectionIndex() == b.addressOf(key).projectionIndex()
          && Arrays.equals(a.canonicalBytes(ha), b.canonicalBytes(hb));
    }
    // Component shape: one two-member SCC plus singletons.
    boolean rec = false;
    for (List<String> members : a.sccMembers().values()) {
      if (members.size() == 2) {
        rec = members.contains(identKey(hashDoc("M"), "M", "even"))
            && members.contains(identKey(hashDoc("M"), "M", "odd"));
      }
    }
    check(ok && rec, "b3-pos-alpha-decl-independent");
  }

  static void posCanonicalRehash() {
    MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
    boolean ok = !r.sccMembers().isEmpty();
    for (Hash256 h : r.sccMembers().keySet()) {
      ok = ok && Hash256.hashRaw(r.canonicalBytes(h)).equals(h);
    }
    check(ok, "b3-pos-canonical-rehash");
  }

  static void posTickStrip() {
    Jstg.Doc plain = hashDoc("M");
    // Same bodies under different source locations: locations never reach
    // the hash, so all three documents hash identically.
    Jstg.Doc tickedA = tickedVariant(plain, "Perf.hs:3:5:7:9:note");
    Jstg.Doc tickedB = tickedVariant(plain, "Other.hs:30:1:40:2");
    MstgSccHasher.Result rPlain = MstgSccHasher.hashDoc(plain);
    MstgSccHasher.Result rA = MstgSccHasher.hashDoc(tickedA);
    MstgSccHasher.Result rB = MstgSccHasher.hashDoc(tickedB);
    boolean ok = rPlain.addresses().equals(rA.addresses())
        && rA.addresses().equals(rB.addresses());
    for (Hash256 h : rPlain.sccMembers().keySet()) {
      ok = ok && Arrays.equals(rPlain.canonicalBytes(h), rA.canonicalBytes(h))
          && Arrays.equals(rA.canonicalBytes(h), rB.canonicalBytes(h));
    }
    // Spans land in the sidecar instead: every binder keeps an entry with
    // the payload it was hashed under.
    boolean spans = !rA.sidecar().keys().isEmpty();
    for (String key : rA.sidecar().keys()) {
      SymbolSidecar.SymbolEntry e = rA.sidecar().byKey(key);
      spans = spans && e != null && e.spans().size() == 1
          && e.spans().get(0).file().equals("Perf.hs")
          && !e.tickTags().isEmpty() && e.lexicalCostCenterId() != 0L;
    }
    check(ok && spans, "b3-pos-tick-strip");
  }

  static void posTyconHash() {
    Jstg.Doc doc = hashDoc("M");
    TyConHasher.Result adts = TyConHasher.hashDoc(doc, java.util.Set.of());
    Jstg.Ident pairTy = tycon("M", "(,)");
    TyConHasher.AdtComponent comp = adts.componentOfTycon(pairTy.key());
    SccAddress.AdtConAddress addr = adts.conAddress(con("M", "(,)").key());
    boolean ok = comp != null && comp.tyconKeys().equals(List.of(pairTy.key()))
        && addr != null && addr.adtHash().equals(comp.hash())
        && addr.tyConIndex() == 0 && addr.conIndex() == 0;
    check(ok, "b3-pos-tycon-hash");
  }

  static void posCostCenterDistinct() {
    Jstg.Doc doc = hashDoc("M");
    MstgSccHasher.Result r = MstgSccHasher.hashDoc(doc);
    String addKey = identKey(doc, "M", "add");
    String answerKey = identKey(doc, "M", "answer");
    SymbolSidecar.SymbolEntry addEntry = r.sidecar().byKey(addKey);
    SymbolSidecar.SymbolEntry answerEntry = r.sidecar().byKey(answerKey);
    boolean ok = addEntry != null && answerEntry != null
        && addEntry.lexicalCostCenterId() != answerEntry.lexicalCostCenterId()
        && r.sidecar().byCostCenterId(addEntry.lexicalCostCenterId()) != null
        && addEntry.address().equals(r.addressOf(addKey));
    check(ok, "b3-pos-costcenter-distinct");
  }

  static void posVecRep() {
    // A binder with a VEC representation exercises the allocation-free VEC
    // rep path and stays deterministic.
    Jstg.Ident id = top("M", "vop", 50);
    Jstg.Ident a = local("va", 51);
    Jstg.Rep vec = Jstg.Rep.vec(2, "int");
    Jstg.Bind b = new Jstg.Bind(new Jstg.Binder(id, List.of(vec), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(a, List.of(vec), false)),
            new Jstg.App(a, List.of()), List.of(vec), false));
    Jstg.Doc doc = new Jstg.Doc("u", "M", List.of(),
        List.of(new Jstg.BindGroup(false, List.of(b))),
        Map.of(), Map.of(), Map.of(), new Jstg.Interface("0", Map.of()));
    MstgSccHasher.Result r1 = MstgSccHasher.hashDoc(doc);
    MstgSccHasher.Result r2 = MstgSccHasher.hashDoc(doc);
    Hash256 h = r1.addressOf(id.key()).sccHash();
    boolean ok = h.equals(r2.addressOf(id.key()).sccHash())
        && Hash256.hashRaw(r1.canonicalBytes(h)).equals(h);
    check(ok, "b3-pos-vec-rep");
  }

  static void posStoreRoundTrip() throws Exception {
    CasStore store = CasStore.inMemory();
    MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
    boolean ok = true;
    for (Map.Entry<Hash256, List<String>> e : r.sccMembers().entrySet()) {
      byte[] canonical = r.canonicalBytes(e.getKey());
      store.putScc(e.getKey(), canonical, Map.of());
      CasStore.Entry back = store.getScc(e.getKey());
      ok = ok && Arrays.equals(back.canonicalBytes(), canonical)
          && store.contains(e.getKey());
    }
    // Deps and sidecar round-trips.
    Hash256 first = r.sccMembers().keySet().iterator().next();
    List<CasStore.DepSlot> deps = List.of(new CasStore.DepSlot(first, 0));
    store.putSccDeps(first, deps);
    ok = ok && store.getSccDeps(first).equals(deps);
    store.putModuleSidecar("u", "M", r.sidecar());
    SymbolSidecar back = store.getModuleSidecar("u", "M");
    ok = ok && back.keys().equals(r.sidecar().keys());
    for (String key : back.keys()) {
      ok = ok && back.byKey(key).lexicalCostCenterId()
          == r.sidecar().byKey(key).lexicalCostCenterId();
    }
    // Partition determinism on the same document.
    List<CasCondyEmitter.SccUnit> p1 = CasCondyEmitter.partition(hashDoc("M"));
    List<CasCondyEmitter.SccUnit> p2 = CasCondyEmitter.partition(hashDoc("M"));
    ok = ok && p1.size() == p2.size();
    for (int i = 0; i < p1.size(); i++) {
      ok = ok && p1.get(i).hash().equals(p2.get(i).hash())
          && p1.get(i).members().equals(p2.get(i).members())
          && Arrays.equals(p1.get(i).canonicalBytes(), p2.get(i).canonicalBytes());
    }
    check(ok, "b3-pos-store-roundtrip");
  }

  static void posEvalSmoke() throws Exception {
    String answerKey = identKey(hashDoc("M"), "M", "answer");
    String result = CasHotEvalWorker.evaluate(hashDoc("M"), answerKey, List.of(),
        1_000_000L, System.nanoTime() + 5_000_000_000L);
    check("42".equals(result), "b3-pos-eval-smoke");
  }

  // ------------------------------------------------------------- negative legs

  static void negCorruptEnvelope() throws Exception {
    Path dir = Files.createTempDirectory("perf-cas-hash-b3");
    CasStore store = CasStore.at(dir);
    MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
    Hash256 h = r.sccMembers().keySet().iterator().next();
    store.putScc(h, r.canonicalBytes(h), Map.of());
    // Flip one payload-hex digit in the stored envelope.
    Path envelope = dir.resolve("v1/mstg/" + h.toHex().substring(0, 2) + "/" + h.toHex()
        + ".scc.json");
    byte[] bytes = Files.readAllBytes(envelope);
    int idx = new String(bytes, StandardCharsets.UTF_8).indexOf("payloadHex");
    bytes[idx + 20] = (byte) (bytes[idx + 20] == '0' ? '1' : '0');
    Files.write(envelope, bytes);
    boolean refused = false;
    try {
      store.readScc(h);
    } catch (CasStore.CorruptedException e) {
      refused = true;
    }
    check(refused, "b3-neg-corrupt-envelope");
  }

  static void negCorruptManifest() throws Exception {
    Path dir = Files.createTempDirectory("perf-cas-hash-b3-manifest");
    CasStore store = CasStore.at(dir);
    MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
    Hash256 h = r.sccMembers().keySet().iterator().next();
    store.putScc(h, r.canonicalBytes(h), Map.of());
    Path manifest = dir.resolve("v1/mstg/" + h.toHex().substring(0, 2) + "/" + h.toHex()
        + ".manifest.json");
    String json = Files.readString(manifest);
    Files.writeString(manifest, json.replace("\"sccBytes\":" + r.canonicalBytes(h).length,
        "\"sccBytes\":" + (r.canonicalBytes(h).length + 1)));
    boolean refused = false;
    try {
      store.readScc(h);
    } catch (CasStore.CorruptedException e) {
      refused = true;
    }
    check(refused, "b3-neg-corrupt-manifest");
  }

  static void negBadInputs() {
    boolean ok = true;
    try {
      Hash256.ofHex("abc");
      ok = false;
    } catch (IllegalArgumentException e) {
      // expected
    }
    try {
      Hash256.of(new byte[31]);
      ok = false;
    } catch (IllegalArgumentException e) {
      // expected
    }
    // Wrong-hash put is refused, never stored.
    try {
      CasStore store = CasStore.inMemory();
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
      Hash256 h = r.sccMembers().keySet().iterator().next();
      byte[] canonical = r.canonicalBytes(h);
      byte[] tampered = canonical.clone();
      tampered[0] ^= 0x01;
      store.putScc(h, tampered, Map.of());
      ok = false;
    } catch (CasStore.CorruptedException e) {
      // expected
    } catch (Exception e) {
      ok = false;
    }
    // Bad class artifact names are refused.
    try {
      CasStore store = CasStore.inMemory();
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
      Hash256 h = r.sccMembers().keySet().iterator().next();
      store.putScc(h, r.canonicalBytes(h), Map.of("a/b", new byte[] {1}));
      ok = false;
    } catch (IllegalArgumentException e) {
      // expected
    } catch (Exception e) {
      ok = false;
    }
    // Missing deps manifest fails closed.
    try {
      CasStore store = CasStore.inMemory();
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
      store.getSccDeps(r.sccMembers().keySet().iterator().next());
      ok = false;
    } catch (java.io.IOException e) {
      // expected
    }
    // Tampered sidecar cost-center id is refused.
    try {
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(hashDoc("M"));
      String json = r.sidecar().toJson();
      String tampered = json.replace("\"cc\":\"", "\"cc\":\"9");
      SymbolSidecar.fromJson(tampered);
      ok = false;
    } catch (ghcjvm.rts.Json.Refused e) {
      // expected
    }
    check(ok, "b3-neg-bad-inputs");
  }

  static void negEvalMisuse() {
    boolean ok = true;
    // Unknown target.
    try {
      CasHotEvalWorker.evaluate(hashDoc("M"), "no.such.binder", List.of(),
          1_000_000L, System.nanoTime() + 5_000_000_000L);
      ok = false;
    } catch (CasHotEvalWorker.EvalFailure e) {
      // expected
    }
    // Empty document.
    try {
      Jstg.Doc empty = new Jstg.Doc("u", "M", List.of(), List.of(), Map.of(), Map.of(),
          Map.of(), new Jstg.Interface("0", Map.of()));
      CasHotEvalWorker.evaluate(empty, null, List.of(),
          1_000_000L, System.nanoTime() + 5_000_000_000L);
      ok = false;
    } catch (CasHotEvalWorker.EvalFailure e) {
      // expected
    }
    // Malformed ticks parse to null (refused span, still stripped).
    for (String t : new String[] {"source F.hs:1", "source", "prof cc", null}) {
      if (SymbolSidecar.parseSourceTick(t) != null) {
        ok = false;
      }
    }
    check(ok, "b3-neg-eval-misuse");
  }

  // ------------------------------------------------------------- timing legs

  static void timingHashDoc() {
    Jstg.Doc doc = hashDoc("M");
    // Warm.
    for (int i = 0; i < 20; i++) {
      MstgSccHasher.hashDoc(doc);
    }
    int iters = 50;
    long start = System.nanoTime();
    int bytes = 0;
    for (int i = 0; i < iters; i++) {
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(doc);
      for (Hash256 h : r.sccMembers().keySet()) {
        bytes += r.canonicalBytes(h).length;
      }
    }
    long elapsed = System.nanoTime() - start;
    boolean ok = bytes > 0;
    check(ok, "b3-timing-hash-doc");
    System.out.println(
        "metric hash-ns-per-op=" + (elapsed / Math.max(1, iters)));
    System.out.println("metric canonical-bytes=" + (bytes / Math.max(1, iters)));
  }

  // ------------------------------------------------------------- entry point

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.err.println("PerfCasHashB3Check takes no arguments");
      System.exit(2);
    }
    reflCompareKeys();
    reflMixAscii();
    reflTickScan();
    reflSplitLine();
    reflParseLit();
    reflEscape();
    reflAdopt();
    posDeterminism();
    posAlphaDeclIndependent();
    posCanonicalRehash();
    posTickStrip();
    posTyconHash();
    posCostCenterDistinct();
    posVecRep();
    posStoreRoundTrip();
    posEvalSmoke();
    negCorruptEnvelope();
    negCorruptManifest();
    negBadInputs();
    negEvalMisuse();
    timingHashDoc();
    System.out.println("ok perf-cas-hash-b3-triad (" + checks + ")");
    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " checks failed");
    }
  }
}
