// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayDeque;
import java.util.Deque;

/**
 * Decides whether rejected bytes still read as a JSON object under lenient
 * rules, mirroring {@code validate._is_json_object}.
 *
 * <p>Python parses the bytes with its forgiving {@code json} module (which
 * accepts whitespace, duplicate keys, any escape, fractions, exponents, and
 * null) and reports V1.1 when the result is an object. This probe implements
 * the same lenient grammar iteratively, so it never overflows the stack: it
 * answers only "object or not", discarding the value itself.
 */
final class Lenient {
  private Lenient() {}

  /** Whether lenient JSON reading of the bytes gives an object. */
  static boolean isJsonObject(byte[] data) {
    String text;
    try {
      text = new String(data, java.nio.charset.StandardCharsets.UTF_8);
    } catch (RuntimeException e) {
      return false;
    }
    // Mirrors text.lstrip("\ufeff"): strip leading byte-order marks.
    int start = 0;
    while (start < text.length() && text.charAt(start) == '﻿') {
      start++;
    }
    try {
      int end = skipValue(text, start);
      end = skipSpace(text, end);
      return end == text.length() && topIsObject(text, start);
    } catch (IllegalStateException e) {
      return false;
    }
  }

  private static boolean topIsObject(String text, int start) {
    int i = skipSpace(text, start);
    return i < text.length() && text.charAt(i) == '{';
  }

  private static int skipSpace(String text, int i) {
    while (i < text.length()) {
      char c = text.charAt(i);
      if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
        i++;
      } else {
        break;
      }
    }
    return i;
  }

  /**
   * Skips one lenient value; returns the end index. Iterative over an
   * explicit stack. Throws {@link IllegalStateException} when the text is
   * not lenient JSON (mirroring {@code ValueError}, and standing in for
   * {@code RecursionError} on pathological nesting).
   */
  private static int skipValue(String text, int start) {
    int i = skipSpace(text, start);
    Deque<Character> stack = new ArrayDeque<>();
    boolean needValue = true;
    // Inside an object just opened (or just after a comma there), a key or
    // the closing brace is expected rather than a bare value.
    boolean needKey = false;
    // A comma was just consumed: a closing bracket next is a trailing comma,
    // which lenient JSON rejects.
    boolean justComma = false;
    while (true) {
      if (needValue) {
        i = skipSpace(text, i);
        if (i >= text.length()) {
          throw new IllegalStateException("end");
        }
        char c = text.charAt(i);
        if (needKey) {
          if (c == '}' && !justComma) {
            stack.pop();
            i++;
            needValue = false;
            needKey = false;
          } else if (c == '"') {
            i = skipString(text, i);
            i = skipSpace(text, i);
            if (i >= text.length() || text.charAt(i) != ':') {
              throw new IllegalStateException("colon");
            }
            i++;
            needValue = true;
            needKey = false;
            justComma = false;
          } else {
            throw new IllegalStateException("key");
          }
        } else if (c == '{') {
          stack.push('}');
          i++;
          needValue = true;
          needKey = true;
          justComma = false;
        } else if (c == '[') {
          stack.push(']');
          i++;
          needValue = true;
          needKey = false;
          justComma = false;
        } else if (c == ']' && !justComma && !stack.isEmpty() && stack.peek() == ']') {
          stack.pop();
          i++;
          needValue = false;
        } else if (c == '"') {
          i = skipString(text, i);
          needValue = false;
          justComma = false;
        } else if (c == 't') {
          i = expectWord(text, i, "true");
          needValue = false;
          justComma = false;
        } else if (c == 'f') {
          i = expectWord(text, i, "false");
          needValue = false;
          justComma = false;
        } else if (c == 'n') {
          i = expectWord(text, i, "null");
          needValue = false;
          justComma = false;
        } else if (c == 'N') {
          // Python's json accepts NaN wherever a value goes.
          i = expectWord(text, i, "NaN");
          needValue = false;
          justComma = false;
        } else if (c == 'I') {
          // Python's json accepts Infinity wherever a value goes.
          i = expectWord(text, i, "Infinity");
          needValue = false;
          justComma = false;
        } else if (c == '-' || (c >= '0' && c <= '9')) {
          i = skipNumber(text, i);
          needValue = false;
          justComma = false;
        } else {
          throw new IllegalStateException("value");
        }
      } else {
        // A value just completed.
        if (stack.isEmpty()) {
          return i;
        }
        i = skipSpace(text, i);
        if (i >= text.length()) {
          throw new IllegalStateException("end");
        }
        char top = stack.peek();
        char d = text.charAt(i);
        if (top == ']') {
          if (d == ',') {
            i++;
            needValue = true;
            justComma = true;
          } else if (d == ']') {
            stack.pop();
            i++;
          } else {
            throw new IllegalStateException("array");
          }
        } else if (d == ',') {
          i++;
          needValue = true;
          needKey = true;
          justComma = true;
        } else if (d == '}') {
          stack.pop();
          i++;
        } else {
          throw new IllegalStateException("object");
        }
      }
    }
  }

  private static int expectWord(String text, int i, String word) {
    if (text.startsWith(word, i)) {
      return i + word.length();
    }
    throw new IllegalStateException("word");
  }

  /**
   * Skips one string under Python {@code json} rules: only {@code " \ / b f
   * n r t} and {@code uXXXX} escapes, and no raw control characters. A bad
   * escape is not lenient JSON (V1.3), where the old code accepted anything.
   */
  private static int skipString(String text, int i) {
    // text.charAt(i) is the opening quote.
    int j = i + 1;
    while (j < text.length()) {
      char c = text.charAt(j);
      if (c == '"') {
        return j + 1;
      }
      if (c == '\\') {
        if (j + 1 >= text.length()) {
          throw new IllegalStateException("string");
        }
        char e = text.charAt(j + 1);
        if (e == '"' || e == '\\' || e == '/' || e == 'b' || e == 'f' || e == 'n' || e == 'r' || e == 't') {
          j += 2;
        } else if (e == 'u') {
          if (j + 5 >= text.length()) {
            throw new IllegalStateException("string");
          }
          for (int k = j + 2; k < j + 6; k++) {
            if (!isHexChar(text.charAt(k))) {
              throw new IllegalStateException("string");
            }
          }
          j += 6;
        } else {
          throw new IllegalStateException("string");
        }
      } else if (c < 0x20) {
        throw new IllegalStateException("string");
      } else {
        j++;
      }
    }
    throw new IllegalStateException("string");
  }

  private static boolean isHexChar(char c) {
    return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F');
  }

  /**
   * Skips one number under Python {@code json} rules: strict JSON numbers
   * (no leading zeros, digits required around {@code .} and exponents) plus
   * {@code -Infinity}. An incomplete number is not lenient JSON (V1.3).
   */
  private static int skipNumber(String text, int i) {
    int j = i;
    if (j < text.length() && text.charAt(j) == '-') {
      if (text.startsWith("-Infinity", j)) {
        return j + "-Infinity".length();
      }
      j++;
    }
    if (j >= text.length()) {
      throw new IllegalStateException("number");
    }
    if (text.charAt(j) == '0') {
      j++;
    } else if (text.charAt(j) >= '1' && text.charAt(j) <= '9') {
      while (j < text.length() && text.charAt(j) >= '0' && text.charAt(j) <= '9') {
        j++;
      }
    } else {
      throw new IllegalStateException("number");
    }
    if (j < text.length() && text.charAt(j) == '.') {
      j++;
      int digits = j;
      while (j < text.length() && text.charAt(j) >= '0' && text.charAt(j) <= '9') {
        j++;
      }
      if (j == digits) {
        throw new IllegalStateException("number");
      }
    }
    if (j < text.length() && (text.charAt(j) == 'e' || text.charAt(j) == 'E')) {
      j++;
      if (j < text.length() && (text.charAt(j) == '+' || text.charAt(j) == '-')) {
        j++;
      }
      int digits = j;
      while (j < text.length() && text.charAt(j) >= '0' && text.charAt(j) <= '9') {
        j++;
      }
      if (j == digits) {
        throw new IllegalStateException("number");
      }
    }
    return j;
  }
}
