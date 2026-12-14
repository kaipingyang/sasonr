// The SAS lexer: a hand-written state machine over code points.
//
// One core serves both token tables (R/lex.R):
// - lex_tokens(): the tokens the parser reads (type, value, line, col); the
//   first error stops the scan;
// - sas_tokens(), lossless: every character of the source belongs to one row,
//   comments, blanks and line feeds included; the scan goes on after an error
//   and the first one is kept.
// Positions are 1-based (cp[0] is a placeholder). Errors and warnings are
// returned as codes; the R wrappers raise the conditions, so nothing here
// builds a condition object.
#include <cpp11.hpp>
#include <cctype>
#include <string>
#include <vector>

using namespace cpp11;

namespace {

enum Tok {
  T_NAME, T_STR, T_STR_MACRO, T_DATE, T_TIME, T_DATETIME, T_NAMELIT, T_HEXSTR,
  T_BITSTR, T_NUM, T_MISSING, T_DOT, T_MACRO_VAR, T_MACRO, T_SEMI, T_LPAREN,
  T_RPAREN, T_COMMA, T_LBRACE, T_RBRACE, T_OP, T_DATALINES, T_DATALINES_END,
  // lossless rows only
  T_WS, T_NEWLINE, T_COMMENT, T_ERROR,
  T_N
};
const char* tok_name[T_N] = {
    "name",    "str",     "str_macro", "date",          "time",   "datetime",
    "namelit", "hexstr",  "bitstr",    "num",           "missing", "dot",
    "macro_var", "macro", "semi",      "lparen",        "rparen", "comma",
    "lbrace",  "rbrace",  "op",        "datalines",     "datalines_end",
    "ws",      "newline", "comment",   "error"};

void put_utf8(std::string& s, int c) {
  if (c < 0x80) {
    s.push_back((char)c);
  } else if (c < 0x800) {
    s.push_back((char)(0xC0 | (c >> 6)));
    s.push_back((char)(0x80 | (c & 0x3F)));
  } else if (c < 0x10000) {
    s.push_back((char)(0xE0 | (c >> 12)));
    s.push_back((char)(0x80 | ((c >> 6) & 0x3F)));
    s.push_back((char)(0x80 | (c & 0x3F)));
  } else {
    s.push_back((char)(0xF0 | (c >> 18)));
    s.push_back((char)(0x80 | ((c >> 12) & 0x3F)));
    s.push_back((char)(0x80 | ((c >> 6) & 0x3F)));
    s.push_back((char)(0x80 | (c & 0x3F)));
  }
}

inline bool is_alpha(int c) {
  return (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || c == 95;
}
inline bool is_digit(int c) { return c >= 48 && c <= 57; }
inline bool is_name_char(int c) { return is_alpha(c) || is_digit(c); }
inline bool is_space(int c) {
  return c == 32 || c == 9 || c == 10 || c == 11 || c == 12 || c == 160;
}
inline bool is_hex(int c) {
  return is_digit(c) || (c >= 65 && c <= 70) || (c >= 97 && c <= 102);
}
inline char lower(int c) { return (c >= 65 && c <= 90) ? (char)(c + 32) : (char)c; }

// error kinds: 1 syntax error, 2 unsupported
struct LexError {
  int kind;
  std::string msg;
  int line;
};

struct Lexer {
  bool lossless = false;
  std::vector<int> cp;  // cp[1..n], carriage returns removed
  int n = 0;
  std::vector<int> line_of, col_of;
  // rows: kind, value, position for line/col; lossless: first and last
  // position (b = a - 1 for a zero-width row)
  std::vector<int> kinds, pos_v, a_v, b_v;
  std::vector<std::string> values;
  std::vector<int> hex_idx;  // rows holding hexadecimal digits (value set in R)
  std::vector<int> warn_line;
  std::vector<int> warn_what;  // 0 %* macro comment, 1 * comment statement
  int last_kind = -1;          // last token row (not trivia, not error)
  int last_row = -1;
  bool stmt_start = true;
  bool has_err = false;
  LexError err{0, "", 0};

  int at(int k) const { return (k >= 1 && k <= n) ? cp[k] : -1; }
  std::string sub(int a, int b) const {
    std::string s;
    for (int k = a; k <= b; ++k) put_utf8(s, cp[k]);
    return s;
  }
  int skip_name(int k) const {
    while (k <= n && is_name_char(cp[k])) ++k;
    return k;
  }
  int skip_digits(int k) const {
    while (k <= n && is_digit(cp[k])) ++k;
    return k;
  }
  // lex_tokens(): throw; lossless: keep the first error and go on
  void fail(int kind, std::string msg, int line) {
    if (!lossless) throw LexError{kind, std::move(msg), line};
    if (!has_err) {
      has_err = true;
      err = LexError{kind, std::move(msg), line};
    }
  }
  void push(int kind, std::string value, int pos, int a, int b) {
    kinds.push_back(kind);
    values.push_back(std::move(value));
    pos_v.push_back(pos);
    if (lossless) {
      a_v.push_back(a);
      b_v.push_back(b);
    }
  }
  void emit(int type, std::string value, int pos, int a, int b) {
    push(type, std::move(value), pos, a, b);
    last_kind = type;
    last_row = (int)kinds.size() - 1;
    stmt_start = (type == T_SEMI || type == T_DATALINES_END);
  }
  // blanks a..b: runs of spaces as `ws`, each line feed as `newline`
  void emit_space(int a, int b) {
    int j = a;
    while (j <= b) {
      if (cp[j] == 10) {
        push(T_NEWLINE, "", j, j, j);
        ++j;
        continue;
      }
      int k = j;
      while (k < b && cp[k + 1] != 10) ++k;
      push(T_WS, "", j, j, k);
      j = k + 1;
    }
  }
  void emit_comment(int a, int b) { push(T_COMMENT, "", a, a, b); }

  static bool value_expecting_kw(const std::string& w) {
    static const char* kw[] = {"if",  "then",  "else", "and", "or",  "not",
                               "until", "while", "to", "by",  "eq",  "ne",
                               "lt",  "le",    "gt",   "ge",  "in",  "min",
                               "max", "contains", "like", "when", "return"};
    std::string l;
    for (unsigned char ch : w) l.push_back(lower(ch));
    for (const char* k : kw)
      if (l == k) return true;
    return false;
  }
  // after these a value is expected, so `.a` is a special missing value
  bool value_position() const {
    if (last_kind < 0) return true;
    switch (last_kind) {
      case T_NAME:
        return value_expecting_kw(values[last_row]);
      case T_NUM: case T_STR: case T_STR_MACRO: case T_DATE: case T_TIME:
      case T_DATETIME: case T_NAMELIT: case T_HEXSTR: case T_MISSING:
      case T_RPAREN: case T_RBRACE: case T_DOT: case T_MACRO_VAR:
        return false;
      default:
        return true;
    }
  }
  // the closing quote of the literal opened at j, or -1
  int close_quote(int j) const {
    int q = cp[j];
    int k = j + 1;
    while (k <= n) {
      if (cp[k] == q) {
        if (at(k + 1) == q) {
          k += 2;
          continue;
        }
        return k;
      }
      ++k;
    }
    return -1;
  }
  // skip a `%*...;` comment (quotes honoured: an unmatched quote swallows the
  // rest of the program) or a `*...;` statement comment (quotes plain)
  int skip_comment_to_semi(int j, int what, bool quotes) {
    while (j <= n) {
      int c = cp[j];
      if (quotes && (c == 39 || c == 34)) {
        int k = close_quote(j);
        if (k < 0) {
          warn_line.push_back(line_of[j]);
          warn_what.push_back(what);
          return n + 1;
        }
        j = k + 1;
        continue;
      }
      if (c == 59) return j + 1;
      ++j;
    }
    return n + 1;
  }
  // cp[s..e] holds only blanks and closed `/* */` comments
  bool datalines_rest_blank(int s, int e) const {
    int j = s;
    while (j <= e) {
      int c = cp[j];
      if (c == 32 || c == 9 || c == 11 || c == 12 || c == 160) {
        ++j;
      } else if (j < e && c == 47 && cp[j + 1] == 42) {
        int k = j + 2;
        while (k < e && !(cp[k] == 42 && cp[k + 1] == 47)) ++k;
        if (k >= e) return false;
        j = k + 2;
      } else {
        return false;
      }
    }
    return true;
  }
  // j: the position just after the `;` of the DATALINES statement
  int lex_datalines(int j, bool four) {
    int e = j;
    while (e <= n && cp[e] != 10) ++e;
    if (lossless) {
      if (e > j) {
        bool blank = true;
        for (int k = j; k < e; ++k)
          if (!is_space(cp[k])) {
            blank = false;
            break;
          }
        if (blank) emit_space(j, e - 1);
        else emit_comment(j, e - 1);
      }
      if (e <= n) push(T_NEWLINE, "", e, e, e);
    } else if (e > j && !datalines_rest_blank(j, e - 1)) {
      fail(2, "text after DATALINES on the same line", line_of[j]);
    }
    j = e + 1;
    for (;;) {
      if (j > n) {
        emit(T_DATALINES_END, "", n, n + 1, n);
        return n + 1;
      }
      e = j;
      while (e <= n && cp[e] != 10) ++e;
      int len = e - j;
      if (four) {
        if (len >= 4 && cp[j] == 59 && cp[j + 1] == 59 && cp[j + 2] == 59 &&
            cp[j + 3] == 59) {
          emit(T_DATALINES_END, "", j, j, j + 3);
          return j + 4;
        }
      } else {
        int nb = 0;
        for (int k = j; k < e; ++k)
          if (!is_space(cp[k])) {
            nb = k;
            break;
          }
        if (nb > 0 && cp[nb] == 59) {
          emit(T_DATALINES_END, "", j, j, nb);
          return nb + 1;
        }
        for (int k = j; k < e; ++k)
          if (cp[k] == 59) {
            fail(2, "a semicolon inside DATALINES data; use DATALINES4", line_of[j]);
            break;
          }
      }
      emit(T_DATALINES, sub(j, e - 1), j, j, e - 1);
      if (lossless && e <= n) push(T_NEWLINE, "", e, e, e);
      j = e + 1;
    }
  }

  void run() {
    int i = 1;
    while (i <= n) {
      int c = cp[i];
      int nx = at(i + 1);
      if (is_space(c)) {
        int k = i;
        while (k < n && is_space(cp[k + 1])) ++k;
        if (lossless) emit_space(i, k);
        i = k + 1;
        continue;
      }
      // block comment: up to the first `*/` whose `*` is at i + 2 or later
      if (c == 47 && nx == 42) {
        int k = i + 2;
        while (k < n && !(cp[k] == 42 && cp[k + 1] == 47)) ++k;
        if (k >= n) {
          fail(1, "unterminated /* comment", line_of[i]);
          emit_comment(i, n);
          i = n + 1;
          continue;
        }
        if (lossless) emit_comment(i, k + 1);
        i = k + 2;
        continue;
      }
      // macro comment %* ... ;
      if (c == 37 && nx == 42) {
        int k = skip_comment_to_semi(i + 2, 0, true);
        if (lossless) emit_comment(i, k - 1);
        i = k;
        continue;
      }
      // statement comment * ... ; (only at statement start)
      if (c == 42 && stmt_start) {
        int k = skip_comment_to_semi(i + 1, 1, false);
        if (lossless) emit_comment(i, k - 1);
        i = k;
        continue;
      }
      // quoted literals with an optional type suffix
      if (c == 39 || c == 34) {
        int k = close_quote(i);
        if (k < 0) {
          fail(1, "unterminated quoted string", line_of[i]);
          push(T_ERROR, sub(i, n), i, i, n);
          i = n + 1;
          continue;
        }
        std::string body;
        for (int p = i + 1; p <= k - 1; ++p) {
          put_utf8(body, cp[p]);
          if (cp[p] == c && p + 1 <= k - 1 && cp[p + 1] == c) ++p;
        }
        int s = skip_name(k + 1);
        std::string suf;
        for (int p = k + 1; p < s; ++p) suf.push_back(lower(cp[p]));
        int type = -1;
        if (suf == "d") type = T_DATE;
        else if (suf == "t") type = T_TIME;
        else if (suf == "dt") type = T_DATETIME;
        else if (suf == "n") type = T_NAMELIT;
        else if (suf == "x") type = T_HEXSTR;
        else if (suf == "b") type = T_BITSTR;
        if (type < 0) {
          type = T_STR;
          s = k + 1;
          if (c == 34) {
            for (int p = i + 1; p <= k - 2; ++p) {
              if ((cp[p] == 37 || cp[p] == 38) &&
                  (is_alpha(cp[p + 1]) || cp[p + 1] == 38)) {
                type = T_STR_MACRO;
                break;
              }
            }
          }
        }
        emit(type, std::move(body), i, i, s - 1);
        i = s;
        continue;
      }
      // names (keywords are names too)
      if (is_alpha(c)) {
        bool was = stmt_start;
        int k = skip_name(i);
        std::string word = sub(i, k - 1);
        std::string low;
        for (unsigned char ch : word) low.push_back(lower(ch));
        emit(T_NAME, std::move(word), i, i, k - 1);
        i = k;
        if (was && (low == "datalines" || low == "cards" || low == "lines" ||
                    low == "datalines4" || low == "cards4" || low == "lines4")) {
          k = i;
          while (k <= n && is_space(cp[k])) ++k;
          if (at(k) == 59) {
            if (lossless && k > i) emit_space(i, k - 1);
            emit(T_SEMI, ";", k, k, k);
            bool four = low.back() == '4';
            if (lossless) {
              // text after `DATALINES;` other than blanks and comments: lexed
              // as tokens, the lines after it are not data
              int e = k + 1;
              while (e <= n && cp[e] != 10) ++e;
              if (e > k + 1 && !datalines_rest_blank(k + 1, e - 1)) {
                fail(2, "text after DATALINES on the same line", line_of[k + 1]);
                i = k + 1;
                continue;
              }
            }
            i = lex_datalines(k + 1, four);
          }
        }
        continue;
      }
      // hexadecimal numeric constants: a digit, hexadecimal digits, then X
      if (is_digit(c)) {
        int k = i;
        while (k <= n && is_hex(cp[k])) ++k;
        int a = at(k);
        if ((a == 88 || a == 120) && !is_name_char(at(k + 1))) {
          std::string hx = sub(i, k - 1);
          if (hx.size() > 13) {
            fail(2, "hexadecimal constant " + hx + "x with more than 13 digits",
                 line_of[i]);
            push(T_ERROR, sub(i, k), i, i, k);
          } else {
            emit(T_NUM, std::move(hx), i, i, k);
            hex_idx.push_back((int)kinds.size());
          }
          i = k + 1;
          continue;
        }
      }
      // numbers: 12, 1.5, .5, 1e3, 10.
      if (is_digit(c) || (c == 46 && is_digit(nx))) {
        int k = skip_digits(i);
        if (at(k) == 46) k = skip_digits(k + 1);
        int a = at(k);
        if (a == 69 || a == 101) {
          int e1 = at(k + 1);
          int skip = is_digit(e1)                                       ? 1
                     : ((e1 == 43 || e1 == 45) && is_digit(at(k + 2))) ? 2
                                                                        : 0;
          if (skip > 0) k = skip_digits(k + skip);
        }
        emit(T_NUM, sub(i, k - 1), i, i, k - 1);
        i = k;
        continue;
      }
      // `.`: missing value, special missing, or a dot; after IN written next
      // to it (`in.ae`) the dot of a two-level name with the libref IN
      if (c == 46) {
        bool libref_in = false;
        if (last_kind == T_NAME && i > 1 && is_name_char(cp[i - 1])) {
          const std::string& v = values[last_row];
          libref_in = v.size() == 2 && lower((unsigned char)v[0]) == 'i' &&
                      lower((unsigned char)v[1]) == 'n';
        }
        if (value_position() && !libref_in) {
          if (is_alpha(nx) && !is_name_char(at(i + 2))) {
            std::string v = ".";
            v.push_back((char)(nx >= 97 && nx <= 122 ? nx - 32 : nx));
            emit(T_MISSING, v, i, i, i + 1);
            i += 2;
          } else {
            emit(T_MISSING, ".", i, i, i);
            i += 1;
          }
        } else {
          emit(T_DOT, ".", i, i, i);
          i += 1;
        }
        continue;
      }
      // macro tokens
      if (c == 38 && (is_alpha(nx) || nx == 38)) {
        int k = i;
        while (k <= n && cp[k] == 38) ++k;
        k = skip_name(k);
        emit(T_MACRO_VAR, sub(i, k - 1), i, i, k - 1);
        i = k;
        continue;
      }
      if (c == 37 && is_alpha(nx)) {
        int k = skip_name(i + 1);
        emit(T_MACRO, sub(i, k - 1), i, i, k - 1);
        i = k;
        continue;
      }
      // punctuation
      int punct = -1;
      switch (c) {
        case 59: punct = T_SEMI; break;
        case 40: punct = T_LPAREN; break;
        case 41: punct = T_RPAREN; break;
        case 44: punct = T_COMMA; break;
        case 123: case 91: punct = T_LBRACE; break;
        case 125: case 93: punct = T_RBRACE; break;
      }
      if (punct >= 0) {
        emit(punct, std::string(1, (char)c), i, i, i);
        i += 1;
        continue;
      }
      // operators (normalised spelling)
      std::string op;
      int len = 1;
      if (c == 42) {
        if (nx == 42) { op = "**"; len = 2; } else op = "*";
      } else if (c == 124 || c == 33 || c == 166) {
        if (nx == c) { op = "||"; len = 2; } else op = "|";
      } else if (c == 60) {
        if (nx == 61) { op = "<="; len = 2; }
        else if (nx == 62) { op = "<>"; len = 2; }
        else op = "<";
      } else if (c == 62) {
        if (nx == 61) { op = ">="; len = 2; }
        else if (nx == 60) { op = "><"; len = 2; }
        else op = ">";
      } else if (c == 61) {
        op = "=";
      } else if (c == 94 || c == 126 || c == 172) {
        if (nx == 61) { op = "^="; len = 2; } else op = "^";
      } else if (c == 38) {
        op = "&";
      } else if (c == 43 || c == 45 || c == 47 || c == 36 || c == 64 || c == 35 ||
                 c == 58 || c == 63) {
        op.push_back((char)c);
      }
      if (op.empty()) {
        std::string ch;
        put_utf8(ch, c);
        fail(1, "unexpected character '" + ch + "'", line_of[i]);
        push(T_ERROR, ch, i, i, i);
        i += 1;
        continue;
      }
      if ((op == "=" || op == "^=" || op == "<" || op == "<=" || op == ">" ||
           op == ">=") &&
          at(i + len) == 58) {
        op += ":";
        len += 1;
      }
      emit(T_OP, std::move(op), i, i, i + len - 1);
      i += len;
    }
  }
};

// Decode valid UTF-8 into `orig` (code points, 1-based); false on invalid
// input (the same rule as utf8ToInt(): overlong forms, surrogates and code
// points above U+10FFFF are invalid).
bool decode(const unsigned char* s, size_t len, std::vector<int>& out) {
  size_t i = 0;
  while (i < len) {
    unsigned b = s[i];
    int c, extra, min;
    if (b < 0x80) {
      out.push_back((int)b);
      ++i;
      continue;
    } else if ((b & 0xE0) == 0xC0) {
      c = b & 0x1F; extra = 1; min = 0x80;
    } else if ((b & 0xF0) == 0xE0) {
      c = b & 0x0F; extra = 2; min = 0x800;
    } else if ((b & 0xF8) == 0xF0) {
      c = b & 0x07; extra = 3; min = 0x10000;
    } else {
      return false;
    }
    if (i + (size_t)extra >= len) return false;
    for (int k = 1; k <= extra; ++k) {
      unsigned t = s[i + k];
      if ((t & 0xC0) != 0x80) return false;
      c = (c << 6) | (int)(t & 0x3F);
    }
    if (c < min || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF)) return false;
    out.push_back(c);
    i += 1 + extra;
  }
  return true;
}

}  // namespace

// The token rows of `text` (one UTF-8 string). `first_line` numbers the first
// line (lex_tokens() of a chunk); `lossless` keeps every character.
[[cpp11::register]]
list lex_cpp(strings text, int first_line, bool lossless) {
  using namespace cpp11::literals;
  Lexer L;
  L.lossless = lossless;
  SEXP ch = STRING_ELT(text, 0);
  std::vector<int> orig;
  orig.reserve((size_t)LENGTH(ch));
  if (!decode((const unsigned char*)CHAR(ch), (size_t)LENGTH(ch), orig)) {
    return writable::list({"invalid"_nm = writable::logicals({TRUE})});
  }
  int norig = (int)orig.size();
  std::vector<int> opos;  // original index (1-based) of each kept position
  L.cp.reserve(orig.size() + 1);
  L.cp.push_back(0);
  opos.push_back(0);
  for (int k = 0; k < norig; ++k) {
    if (orig[k] != 13) {
      L.cp.push_back(orig[k]);
      opos.push_back(k + 1);
    }
  }
  int n = L.n = (int)L.cp.size() - 1;
  L.line_of.assign(n + 1, 0);
  L.col_of.assign(n + 1, 0);
  {
    int line = first_line, col = 0;
    for (int k = 1; k <= n; ++k) {
      ++col;
      L.line_of[k] = line;
      L.col_of[k] = col;
      if (L.cp[k] == 10) {
        ++line;
        col = 0;
      }
    }
  }
  size_t guess = (size_t)n / (lossless ? 2 : 3) + 16;
  L.kinds.reserve(guess);
  L.values.reserve(guess);
  L.pos_v.reserve(guess);
  if (lossless) {
    L.a_v.reserve(guess);
    L.b_v.reserve(guess);
  }
  if (n > 0) {
    try {
      L.run();
    } catch (LexError& e) {
      L.has_err = true;
      L.err = e;
    }
  }

  R_xlen_t m = (R_xlen_t)L.kinds.size();
  SEXP tn[T_N];
  for (int t = 0; t < T_N; ++t) tn[t] = Rf_mkCharCE(tok_name[t], CE_UTF8);
  writable::strings kind(m), value(m);
  writable::integers line(m), col(m);
  for (R_xlen_t k = 0; k < m; ++k) {
    int p = L.pos_v[k] <= n ? L.pos_v[k] : n;
    SET_STRING_ELT(kind, k, tn[L.kinds[k]]);
    line[k] = L.line_of[p];
    col[k] = L.col_of[p];
  }
  writable::list out;
  if (lossless) {
    // text: each non-empty row runs from the character after the previous
    // non-empty row to its own last character (carriage returns join the row
    // after them); the last non-empty row runs to the end of the source
    writable::strings txt(m);
    writable::integers end_line(m), end_col(m);
    R_xlen_t last_wide = -1;
    for (R_xlen_t k = 0; k < m; ++k)
      if (L.b_v[k] >= L.a_v[k]) last_wide = k;
    int st = 1;
    SEXP empty = Rf_mkCharCE("", CE_UTF8);
    for (R_xlen_t k = 0; k < m; ++k) {
      int a = L.a_v[k], b = L.b_v[k];
      int kd = L.kinds[k];
      bool trivia = kd == T_WS || kd == T_NEWLINE || kd == T_COMMENT;
      if (b >= a) {
        int en = k == last_wide ? norig : opos[b];
        std::string s;
        for (int q = st; q <= en; ++q) put_utf8(s, orig[q - 1]);
        SEXP cs = Rf_mkCharLenCE(s.data(), (int)s.size(), CE_UTF8);
        SET_STRING_ELT(txt, k, cs);
        if (trivia) SET_STRING_ELT(value, k, cs);
        st = opos[b] + 1;
      } else {
        SET_STRING_ELT(txt, k, empty);
        if (trivia) SET_STRING_ELT(value, k, empty);
      }
      if (!trivia) {
        const std::string& v = L.values[k];
        SET_STRING_ELT(value, k, Rf_mkCharLenCE(v.data(), (int)v.size(), CE_UTF8));
      }
      if (b >= 1 && b >= a) {
        end_line[k] = L.line_of[b];
        end_col[k] = L.col_of[b];
      } else {
        end_line[k] = line[k];
        end_col[k] = col[k] - 1;
      }
    }
    out.push_back("kind"_nm = kind);
    out.push_back("text"_nm = txt);
    out.push_back("value"_nm = value);
    out.push_back("line"_nm = line);
    out.push_back("col"_nm = col);
    out.push_back("end_line"_nm = end_line);
    out.push_back("end_col"_nm = end_col);
  } else {
    for (R_xlen_t k = 0; k < m; ++k) {
      const std::string& v = L.values[k];
      SET_STRING_ELT(value, k, Rf_mkCharLenCE(v.data(), (int)v.size(), CE_UTF8));
    }
    out.push_back("type"_nm = kind);
    out.push_back("value"_nm = value);
    out.push_back("line"_nm = line);
    out.push_back("col"_nm = col);
  }
  out.push_back("hex"_nm = writable::integers(L.hex_idx.begin(), L.hex_idx.end()));
  out.push_back("warn_line"_nm =
                    writable::integers(L.warn_line.begin(), L.warn_line.end()));
  out.push_back("warn_what"_nm =
                    writable::integers(L.warn_what.begin(), L.warn_what.end()));
  out.push_back("err_kind"_nm = writable::integers({L.has_err ? L.err.kind : 0}));
  out.push_back("err_msg"_nm = writable::strings({L.err.msg}));
  out.push_back("err_line"_nm = writable::integers({L.err.line}));
  out.push_back("norig"_nm = writable::integers({norig}));
  return out;
}
