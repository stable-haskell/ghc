// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Top;
import ghcjvm.compiler.Admission.TopKind;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.StringItem;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** Differential lookup and public mutable-list boundary checks; no timings. */
public final class TopLookupCheck {
  private TopLookupCheck() {}
  private static int checks;

  public static void main(String[] args) throws Exception {
    kinds(); duplicates(); guardsAndSnapshots(); mutablePublicApi(); classificationAtLookup();
    Doc fixture = Reader.read(Files.readAllBytes(Path.of(args[0])));
    Admission scan = new Admission(Map.of(fixture.module(), fixture));
    Admission indexed = Admission.forFrozenProgram(Map.of(fixture.module(), fixture));
    for (Item item : fixture.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          check("real Reader binding admission unchanged " + bind.binder().id().pretty(),
              scan.admitBind(fixture, bind).equals(indexed.admitBind(fixture, bind)));
        }
      } else if (item instanceof StringItem) {
        check("real Reader string admission unchanged", scan.admit(fixture, item).equals(indexed.admit(fixture, item)));
      }
    }
    System.out.println("TopLookupCheck: " + checks + " checks passed");
  }

  private static Ident id(String key, String unit, String module) {
    return new Ident(key, "binding", unit, module, "v", key, null, -1);
  }
  private static Binder binder(Ident id) { return new Binder(id, List.of(Rep.LIFTED), true); }
  private static Bind closure(Ident id, String update, List<Binder> args) {
    return new Bind(binder(id), new Closure(update, "dont-care", List.of(), args, null, List.of(Rep.LIFTED), false));
  }
  private static List<Binder> arguments(int count) {
    List<Binder> args = new ArrayList<>();
    for (int i = 0; i < count; i++) { args.add(binder(id("arg" + i, null, null))); }
    return args;
  }
  private static Doc doc(String module, List<Item> items) {
    return new Doc("u", module, List.of(), items, Map.of(), Map.of(), Map.of(),
        new Jstg.Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void same(String name, Map<String, Doc> program, Ident query,
      TopKind kind, int arity, Doc doc, Bind bind) {
    Top scan = new Admission(program).top(query);
    Top indexed = Admission.forFrozenProgram(program).top(query);
    check(name + " scan/index match", scan == null ? indexed == null : scan.equals(indexed));
    check(name + " exact kind/arity/doc/bind identity", scan != null && indexed != null
        && scan.kind() == kind && indexed.kind() == kind && scan.arity() == arity && indexed.arity() == arity
        && scan.doc() == doc && indexed.doc() == doc && scan.bind() == bind && indexed.bind() == bind);
  }

  private static void kinds() {
    for (String update : List.of("updatable", "single-entry", "reentrant")) {
      for (int arity : new int[] {0, 1, 3}) {
        Ident key = id(update + arity, "u", "M"); Bind bind = closure(key, update, arguments(arity));
        Doc doc = doc("M", List.of(new BindGroup(false, List.of(bind))));
        TopKind kind = arity == 0 && !update.equals("reentrant") ? TopKind.THUNK
            : arity > 0 && update.equals("reentrant") ? TopKind.FUNCTION : TopKind.OTHER;
        same(update + " arity=" + arity, Map.of("M", doc), key, kind,
            kind == TopKind.FUNCTION ? arity : 0, doc, bind);
      }
    }
    Ident key = id("con", "u", "M");
    Bind con = new Bind(binder(key), new ConRhs("dont-care", id("C", "u", "M"), List.of(), List.of()));
    Doc constructor = doc("M", List.of(new BindGroup(false, List.of(con))));
    same("constructor", Map.of("M", constructor), key, TopKind.STATIC_CON, 0, constructor, con);
    StringItem string = new StringItem(binder(key), new byte[] {1, 2}); Doc strings = doc("M", List.of(string));
    same("string address", Map.of("M", strings), key, TopKind.ADDR, 0, strings, null);
  }

  private static void duplicates() {
    Ident key = id("duplicate", "u", "M");
    Bind first = closure(key, "updatable", List.of()); Bind later = closure(key, "reentrant", arguments(3));
    Bind invalid = new Bind(binder(key), new Closure(null, null, null, null, null, null, false));
    Doc within = doc("M", List.of(new BindGroup(false, List.of(first, later, invalid))));
    same("duplicate within group ignores invalid shadow", Map.of("M", within), key, TopKind.THUNK, 0, within, first);
    Doc across = doc("M", List.of(new BindGroup(false, List.of(first)), new BindGroup(true, List.of(later, invalid))));
    same("duplicate across groups", Map.of("M", across), key, TopKind.THUNK, 0, across, first);
    StringItem string = new StringItem(binder(key), new byte[] {42});
    Doc bindFirst = doc("M", List.of(new BindGroup(false, List.of(first)), string));
    same("Bind before String", Map.of("M", bindFirst), key, TopKind.THUNK, 0, bindFirst, first);
    Doc stringFirst = doc("M", List.of(string, new BindGroup(false, List.of(invalid, first))));
    same("String before invalid Bind", Map.of("M", stringFirst), key, TopKind.ADDR, 0, stringFirst, null);
    Doc strings = doc("M", List.of(string, new StringItem(binder(key), new byte[] {43}), new BindGroup(false, List.of(first))));
    same("duplicate Strings before Bind", Map.of("M", strings), key, TopKind.ADDR, 0, strings, null);

    Ident badKey = id("unqueried-invalid", "u", "M");
    Bind bad = new Bind(binder(badKey), invalid.rhs());
    Doc keysOnly = doc("M", List.of(new BindGroup(false, List.of(first, bad))));
    Admission indexed = Admission.forFrozenProgram(Map.of("M", keysOnly));
    check("index builds without inspecting unqueried RHS", indexed.top(key).bind() == first);
    check("invalid RHS still inspected only at lookup", fails(new Admission(Map.of("M", keysOnly)), badKey) && fails(indexed, badKey));
  }

  private static boolean fails(Admission admission, Ident id) {
    try { admission.top(id); return false; } catch (NullPointerException expected) { return true; }
  }

  private static void guardsAndSnapshots() {
    Ident key = id("key", "u", "EntryKey"); Bind bind = closure(key, "reentrant", arguments(1));
    Doc original = doc("DifferentDeclaredModule", List.of(new BindGroup(false, List.of(bind))));
    Map<String, Doc> map = new HashMap<>(); map.put("EntryKey", original);
    Admission scan = new Admission(map); Admission indexed = Admission.forFrozenProgram(map);
    for (Ident miss : List.of(id("key", "u", null), id("key", "u", "absent"),
        id("missing-key", "u", "EntryKey"), id("key", "wrong-unit", "EntryKey"))) {
      check("guard miss " + miss.unit() + ":" + miss.module() + ":" + miss.key(), scan.top(miss) == null && indexed.top(miss) == null);
    }
    Ident equalKey = id(new String(key.key()), "u", "EntryKey");
    check("distinct identity objects match exact key string", equalKey != key && equalKey.key() != key.key()
        && scan.top(equalKey).bind() == bind && indexed.top(equalKey).bind() == bind);
    check("program entry key overrides Doc.module", scan.top(key).doc() == original && indexed.top(key).doc() == original);
    map.put("EntryKey", doc("replacement", List.of())); map.put("new-module", original); map.remove("EntryKey");
    check("outer map mutation preserves copied program", scan.top(key).doc() == original && indexed.top(key).doc() == original);
    check("outer added module remains absent", scan.top(id("key", "u", "new-module")) == null && indexed.top(id("key", "u", "new-module")) == null);
  }

  private static void mutablePublicApi() {
    Ident key = id("mutable", "u", "M"); Bind first = closure(key, "reentrant", arguments(1));
    List<Bind> binds = new ArrayList<>(List.of(first)); List<Item> items = new ArrayList<>(List.of(new BindGroup(false, binds)));
    Admission publicApi = new Admission(Map.of("M", doc("M", items)));
    check("public API initially sees binding", publicApi.top(key).bind() == first);
    binds.clear(); check("public API sees group removal", publicApi.top(key) == null);
    Bind replacement = closure(key, "reentrant", arguments(3)); binds.add(replacement);
    check("public API sees group addition", publicApi.top(key).bind() == replacement && publicApi.top(key).arity() == 3);
    items.clear(); check("public API sees document item removal", publicApi.top(key) == null);
    items.add(new StringItem(binder(key), new byte[] {7}));
    check("public API sees String addition", publicApi.top(key).kind() == TopKind.ADDR && publicApi.top(key).bind() == null);
  }

  private static void classificationAtLookup() {
    Ident key = id("classification", "u", "M"); List<Binder> args = arguments(1);
    Bind bind = closure(key, "reentrant", args); Doc doc = doc("M", List.of(new BindGroup(false, List.of(bind))));
    Admission scan = new Admission(Map.of("M", doc)); Admission indexed = Admission.forFrozenProgram(Map.of("M", doc));
    args.clear();
    check("classification is not cached at build", scan.top(key).kind() == TopKind.OTHER && indexed.top(key).kind() == TopKind.OTHER);
    args.addAll(arguments(3));
    check("arity is evaluated at lookup", scan.top(key).arity() == 3 && indexed.top(key).arity() == 3
        && scan.top(key).bind() == bind && indexed.top(key).bind() == bind);
  }

  private static void check(String name, boolean condition) {
    if (!condition) { throw new AssertionError(name); }
    checks++; System.out.println("PASS " + name);
  }
}
