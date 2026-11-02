// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.rts.Json;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Direct Reader-to-Admission literal range regression. */
public final class LiteralAdmissionRangeCheck {
  private LiteralAdmissionRangeCheck() {}

  private static final Path STATIC_FIXTURE =
      Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/nulladdr/NullAddrMixed.jstg.json");
  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private record Range(String type, String low, String high, String below, String above) {}

  private static void check(String name, boolean ok, Object detail) {
    if (ok) {
      checks++;
      System.out.println("PASS literal-admission-range: " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.err.println("FAIL literal-admission-range: " + name + " :: " + detail);
    }
  }

  private static final List<Range> RANGES = List.of(
      new Range("int", "-9223372036854775808", "9223372036854775807",
          "-9223372036854775809", "9223372036854775808"),
      new Range("int8", "-128", "127", "-129", "128"),
      new Range("int16", "-32768", "32767", "-32769", "32768"),
      new Range("int32", "-2147483648", "2147483647", "-2147483649", "2147483648"),
      new Range("int64", "-9223372036854775808", "9223372036854775807",
          "-9223372036854775809", "9223372036854775808"),
      new Range("word", "0", "18446744073709551615", "-1", "18446744073709551616"),
      new Range("word8", "0", "255", "-1", "256"),
      new Range("word16", "0", "65535", "-1", "65536"),
      new Range("word32", "0", "4294967295", "-1", "4294967296"),
      new Range("word64", "0", "18446744073709551615", "-1", "18446744073709551616"));

  private static String number(String type, String value) {
    return "{\"l\":\"number\",\"type\":\"" + type + "\",\"value\":\"" + value + "\"}";
  }

  private static String charLiteral(String value) {
    return "{\"l\":\"char\",\"value\":\"" + value + "\"}";
  }

  private static String bits(String kind, String value) {
    return "{\"bits\":\"" + value + "\",\"l\":\"" + kind + "\"}";
  }

  private static String litExpr(String literal) {
    return "{\"e\":\"lit\",\"lit\":" + literal + "}";
  }

  private static String doc(String body, String argRep, String resultRep) {
    return "{\"bindings\":[{\"binds\":[{\"binder\":{" +
        "\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"LiteralAdmissionRange\"," +
        "\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}," +
        "\"rhs\":{\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"x\"," +
        "\"ns\":\"v\",\"ord\":0},\"reps\":[\"" + argRep + "\"]}]," +
        "\"body\":" + body + ",\"ccs\":\"dont-care\",\"free\":[]," +
        "\"kind\":\"closure\",\"type_reps\":[\"" + resultRep + "\"],\"update\":\"reentrant\"}}]," +
        "\"kind\":\"bind\",\"rec\":false}],\"constructors\":[],\"externals\":[]," +
        "\"format\":\"jstg\",\"interface\":{\"hash\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",\"imports\":[]}," +
        "\"module\":{\"name\":\"LiteralAdmissionRange\",\"unit\":\"main\"}," +
        "\"opt\":\"-O0\",\"opt_flags\":[\"Opt_ForceRecomp\"]," +
        "\"producer\":{\"frontend\":\"literal-admission-check\",\"ghc\":\"9.14\"}," +
        "\"profile\":{\"jstg_abi\":\"jstg-2.0-draft\",\"machine_model\":\"jvm64\"," +
        "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\",\"word_bits\":64}," +
        "\"requires\":[],\"tycons\":[],\"version\":\"2.0-draft\"}";
  }

  private static Doc readDoc(String text) throws Json.Refused {
    return Reader.read(text.getBytes(StandardCharsets.UTF_8));
  }

  private static Admission.Verdict admit(Doc doc, String bindingName) {
    Bind found = null;
    for (var item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          if (bind.binder().id().name().equals(bindingName)) {
            found = bind;
            break;
          }
        }
      }
      if (found != null) {
        break;
      }
    }
    if (found == null) {
      throw new AssertionError("missing fixture binding " + bindingName);
    }
    return Admission.forFrozenProgram(Map.of(doc.module(), doc)).admitBind(doc, found);
  }

  private static Admission.Verdict admitBody(String literal, String argRep, String resultRep)
      throws Json.Refused {
    return admit(readDoc(doc(litExpr(literal), argRep, resultRep)), "entry");
  }

  private static String refusal(String name, Admission.Verdict verdict) {
    String text = verdict.refusal();
    check(name, text != null && !text.isBlank(), text);
    return text;
  }

  private static Lit directLiteral(String literal, String argRep, String resultRep)
      throws Json.Refused {
    Doc parsed = readDoc(doc(litExpr(literal), argRep, resultRep));
    Bind bind = ((BindGroup) parsed.bindings().getFirst()).binds().getFirst();
    return ((LitE) ((Closure) bind.rhs()).body()).lit();
  }

  private static void rangeCases() throws Exception {
    for (Range range : RANGES) {
      String resultRep = range.type();
      for (String edge : List.of(range.low(), range.high())) {
        Admission.Verdict verdict = admitBody(number(range.type(), edge), "int", resultRep);
        check(range.type() + " admits boundary " + edge, verdict.refusal() == null, verdict.refusal());
        long expected = new BigInteger(edge).longValue();
        Codegen.Val lowered = Codegen.literal(directLiteral(number(range.type(), edge), "int", resultRep));
        check(range.type() + " lowers boundary without changing machine bits " + edge,
            lowered.word() != null && lowered.word() == expected, lowered.word());
      }
      refusal(range.type() + " refuses below minimum " + range.below(),
          admitBody(number(range.type(), range.below()), "int", resultRep));
      refusal(range.type() + " refuses above maximum " + range.above(),
          admitBody(number(range.type(), range.above()), "int", resultRep));
    }
  }

  private static void decimalGrammarCases() throws Exception {
    for (String malformed : List.of("+1", "01", "-0", "١", "100000000000000000000")) {
      refusal("int8 refuses noncanonical decimal " + malformed,
          admitBody(number("int8", malformed), "int", "int8"));
    }
    Admission.Verdict bignat = admitBody(number("bignat", "1"), "int", "int");
    check("bignat unsupported behavior remains a refusal",
        bignat.refusal() != null && bignat.refusal().toLowerCase().contains("bignat"), bignat.refusal());
    refusal("unknown numeric type remains a refusal",
        admitBody(number("int128", "1"), "int", "int"));
  }

  private static void charCases() throws Exception {
    // JSTG V7.2 is a code-point bound, so surrogate code points remain admitted.
    for (String value : List.of("0", "55296", "1114111")) {
      Admission.Verdict verdict = admitBody(charLiteral(value), "int", "word");
      check("Char admits schema code point " + value, verdict.refusal() == null, verdict.refusal());
      Codegen.Val lowered = Codegen.literal(directLiteral(charLiteral(value), "int", "word"));
      check("Char code point lowers unchanged " + value,
          lowered.word() != null && lowered.word() == Long.parseLong(value), lowered.word());
    }
    for (String value : List.of("-1", "1114112", "+1", "١")) {
      refusal("Char refuses non-code-point spelling " + value,
          admitBody(charLiteral(value), "int", "word"));
    }
  }

  private static void floatCases() throws Exception {
    Map<String, Long> floatBits = new LinkedHashMap<>();
    floatBits.put("00000000", 0L);
    floatBits.put("80000000", 0x80000000L);
    floatBits.put("7fc01234", 0x7fc01234L);
    Map<String, Long> doubleBits = new LinkedHashMap<>();
    doubleBits.put("0000000000000000", 0L);
    doubleBits.put("8000000000000000", Long.MIN_VALUE);
    doubleBits.put("7ff8000000000042", 0x7ff8000000000042L);
    for (var entry : floatBits.entrySet()) {
      check("Float accepts exact lower-hex bits " + entry.getKey(),
          admitBody(bits("float", entry.getKey()), "int", "float").refusal() == null,
          entry.getKey());
      Codegen.Val lowered = Codegen.literal(directLiteral(bits("float", entry.getKey()), "int", "float"));
      check("Float preserves raw zero/NaN bits " + entry.getKey(),
          lowered.word() != null && lowered.word().longValue() == entry.getValue(), lowered.word());
    }
    for (var entry : doubleBits.entrySet()) {
      check("Double accepts exact lower-hex bits " + entry.getKey(),
          admitBody(bits("double", entry.getKey()), "int", "double").refusal() == null,
          entry.getKey());
      Codegen.Val lowered = Codegen.literal(directLiteral(bits("double", entry.getKey()), "int", "double"));
      check("Double preserves raw zero/NaN bits " + entry.getKey(),
          lowered.word() != null && lowered.word().longValue() == entry.getValue(), lowered.word());
    }
    for (String malformed : List.of("0", "100000000", "7FC00000", "zzzzzzzz")) {
      refusal("Float refuses malformed bit token " + malformed,
          admitBody(bits("float", malformed), "int", "float"));
    }
    for (String malformed : List.of("0", "000000000000000", "7FF8000000000000", "zzzzzzzzzzzzzzzz")) {
      refusal("Double refuses malformed bit token " + malformed,
          admitBody(bits("double", malformed), "int", "double"));
    }
  }

  private static String int8PlusBody(String literal) {
    return "{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0}}," +
        "{\"lit\":" + literal + "}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"plusInt8#\"}," +
        "\"result_reps\":[\"int8\"]}";
  }

  private static void contextCases() throws Exception {
    Admission.Verdict argOk = admit(readDoc(doc(int8PlusBody(number("int8", "127")), "int8", "int8")), "entry");
    check("Int8 literal argument admits at maximum", argOk.refusal() == null, argOk.refusal());
    refusal("Int8 literal argument refuses above maximum",
        admit(readDoc(doc(int8PlusBody(number("int8", "128")), "int8", "int8")), "entry"));

    Admission.Verdict altOk =
        admit(readDoc(doc(caseExpression(number("int8", "127")), "int8", "int8")), "entry");
    check("Int8 literal alternative admits at maximum", altOk.refusal() == null, altOk.refusal());
    refusal("Int8 literal alternative refuses above maximum",
        admit(readDoc(doc(caseExpression(number("int8", "128")), "int8", "int8")), "entry"));
  }

  private static String caseExpression(String alternative) {
    String wild = "{\"id\":{\"entity\":\"binding\",\"name\":\"wild\",\"ns\":\"v\",\"ord\":1}," +
        "\"reps\":[\"int8\"]}";
    return "{\"alt_type\":{\"rep\":\"int8\",\"t\":\"prim\"}," +
        "\"alts\":[{\"binders\":[],\"con\":{\"c\":\"lit\",\"lit\":" + alternative +
        "},\"rhs\":" + litExpr(number("int8", "0")) + "}]," +
        "\"binder\":" + wild + ",\"e\":\"case\",\"scrut\":" + litExpr(number("int8", "0")) + "}";
  }

  private static void staticWordCases() throws Exception {
    String original = Files.readString(STATIC_FIXTURE, StandardCharsets.UTF_8);
    String marker = "\"value\":\"11\"";
    if (original.indexOf(marker) < 0 || original.indexOf(marker) != original.lastIndexOf(marker)) {
      throw new AssertionError("static literal fixture drift");
    }
    for (String value : List.of("0", "18446744073709551615")) {
      String changed = original.replace(marker, "\"value\":\"" + value + "\"");
      Doc parsed = readDoc(changed);
      check("static Word argument admits " + value,
          admit(parsed, "value").refusal() == null, admit(parsed, "value").refusal());
    }
    String invalid = original.replace(marker, "\"value\":\"18446744073709551616\"");
    refusal("static Word argument refuses above maximum", admit(readDoc(invalid), "value"));
  }

  public static void main(String[] args) throws Exception {
    rangeCases();
    decimalGrammarCases();
    charCases();
    floatCases();
    contextCases();
    staticWordCases();
    if (!FAILURES.isEmpty()) {
      throw new AssertionError("literal admission failures: " + FAILURES);
    }
    System.out.println("ALL " + checks + " literal admission range checks passed");
  }
}
