// The DATA step expression parser core (Pratt), shared by parse_expr.cpp and
// parse_stmt.cpp; see parse_expr.cpp for the scope. Each translation unit
// gets its own copy (anonymous namespace).
#pragma once
#include <cpp11.hpp>
#include <climits>
#include <cstring>
#include <vector>

using namespace cpp11;

namespace {

// token types (match() of the type names in R, 0 for any other type)
enum {
  Y_OTHER = 0, Y_NAME, Y_NUM, Y_STR, Y_DATE, Y_TIME, Y_DATETIME, Y_MISSING,
  Y_DOT, Y_SEMI, Y_LPAREN, Y_RPAREN, Y_COMMA, Y_LBRACE, Y_RBRACE, Y_OP,
  Y_EOF = -1
};

// node kinds (the order of cparse_kinds in R)
enum {
  K_NUM = 0, K_DT, K_STR, K_MISSING, K_VAR, K_UNARY, K_BINARY, K_COMPARE,
  K_CHAIN, K_IN, K_CALL, K_ARRAY, K_OMITTED, K_RANGE
};

// operators (the order of cparse_ops in R)
enum {
  O_EQ = 0, O_NE, O_LT, O_LE, O_GT, O_GE, O_OR, O_AND, O_CAT, O_PLUS, O_MINUS,
  O_MUL, O_DIV, O_POW, O_MIN, O_MAX, O_NOT
};

// slots (the order of cparse_slots in R; 0 for a root)
enum { S_ROOT = 0, S_ARG, S_LHS, S_RHS, S_ARGS, S_ITEMS, S_INDEX };

struct Node {
  int kind;
  int tok = NA_INTEGER, tok2 = NA_INTEGER;
  int flag = 0;  // missing: code form; var: FIRST./LAST.; compare: colon; in: negate
  int sgn = 0, sgn2 = 0;  // sign of a constant (0 none, 1 +, -1 -)
  int op = NA_INTEGER;
  int line = NA_INTEGER, col = NA_INTEGER;
  int sp1 = NA_INTEGER, sp2 = NA_INTEGER;
  std::vector<int> kids;
  std::vector<int> ops;  // chain: op * 2 + colon
  // statement nodes (parse_stmt.cpp): slot and position of each child, payload
  std::vector<int> ks, kp, pay;
};

struct Info {
  int kind = 0;  // 0 none, 1 binary, 2 cmp, 3 in
  int op = 0, colon = 0, bp = 0, right = 0, ntok = 1, negate = 0;
};

struct Frame {
  char t;
  int start = 0, min_bp = 0, lhs = -1;
  bool have_lhs = false, last_cmp = false;
  int cond_bp = -1;
  Info pend;
  bool has_pend = false;
  int pend_line = 0, pend_col = 0;
  // U frames
  int op = 0, line = 0, col = 0;
  bool has_col = true;
};

struct Fail {};

struct P {
  const int* type;
  SEXP value, low;
  const int* line;
  const int* col;
  int n, pos;
  SEXP arrays;
  std::vector<Node> nodes;
  int depth = 0;
  int n_paren = 0;
  // positions of `<>` read as MAX (p$minmax of peek_infix() in R)
  mutable std::vector<int> minmax;

  int ty(int k = 0) const {
    int j = pos + k;
    return j > n ? Y_EOF : type[j - 1];
  }
  const char* val(int k = 0) const {
    int j = pos + k;
    return j > n ? "" : CHAR(STRING_ELT(value, j - 1));
  }
  const char* lo(int k = 0) const {
    int j = pos + k;
    return j > n ? "" : CHAR(STRING_ELT(low, j - 1));
  }
  int tk_line(int k = 0) const {
    int j = pos + k;
    return line[(j < n ? j : n) - 1];
  }
  int tk_col(int k = 0) const {
    int j = pos + k;
    return col[(j < n ? j : n) - 1];
  }
  bool is_op(const char* o, int k = 0) const {
    return ty(k) == Y_OP && std::strcmp(val(k), o) == 0;
  }
  bool is_kw(const char* w, int k = 0) const {
    return ty(k) == Y_NAME && std::strcmp(lo(k), w) == 0;
  }
  static int nchar(const char* s) {
    int c = 0;
    for (; *s; ++s) {
      if ((*s & 0xC0) != 0x80) ++c;
    }
    return c;
  }
  bool adjacent(int k1, int k2) const {
    int a = pos + k1, b = pos + k2;
    if (b > n) return false;
    return line[a - 1] == line[b - 1] &&
           col[b - 1] == col[a - 1] + nchar(CHAR(STRING_ELT(value, a - 1)));
  }
  bool in_arrays(const char* s) const {
    R_xlen_t m = Rf_xlength(arrays);
    for (R_xlen_t i = 0; i < m; ++i) {
      if (std::strcmp(CHAR(STRING_ELT(arrays, i)), s) == 0) return true;
    }
    return false;
  }

  int add(Node&& x) {
    nodes.push_back(std::move(x));
    return (int)nodes.size() - 1;
  }
  void span(int id, int start) {
    Node& x = nodes[id];
    x.sp1 = start;
    x.sp2 = start > pos - 1 ? start : pos - 1;
  }

  static int cmp_op(const char* base) {
    static const char* c[] = {"=", "^=", "<", "<=", ">", ">="};
    for (int i = 0; i < 6; ++i) {
      if (std::strcmp(base, c[i]) == 0) return i;
    }
    return -1;
  }

  // peek_infix() in the DATA step context
  Info peek_infix() const {
    Info r;
    int t = ty();
    if (t == Y_OP) {
      const char* v = val();
      // sub(":", "", v): the first colon removed
      char base[8];
      size_t L = std::strlen(v);
      if (L < sizeof base) {
        size_t j = 0;
        bool gone = false;
        for (size_t i = 0; i < L; ++i) {
          if (!gone && v[i] == ':') {
            gone = true;
            continue;
          }
          base[j++] = v[i];
        }
        base[j] = 0;
        int c = cmp_op(base);
        if (c >= 0) {
          r.kind = 2;
          r.op = c;
          r.colon = L > 0 && v[L - 1] == ':';
          r.bp = 40;
          return r;
        }
      }
      r.kind = 1;
      if (!std::strcmp(v, "|")) { r.op = O_OR; r.bp = 10; }
      else if (!std::strcmp(v, "&")) { r.op = O_AND; r.bp = 20; }
      else if (!std::strcmp(v, "||")) { r.op = O_CAT; r.bp = 60; }
      else if (!std::strcmp(v, "+")) { r.op = O_PLUS; r.bp = 70; }
      else if (!std::strcmp(v, "-")) { r.op = O_MINUS; r.bp = 70; }
      else if (!std::strcmp(v, "*")) { r.op = O_MUL; r.bp = 80; }
      else if (!std::strcmp(v, "/")) { r.op = O_DIV; r.bp = 80; }
      else if (!std::strcmp(v, "**")) { r.op = O_POW; r.bp = 90; r.right = 1; }
      else if (!std::strcmp(v, "><")) { r.op = O_MIN; r.bp = 90; r.right = 1; }
      else if (!std::strcmp(v, "<>")) {
        r.op = O_MAX; r.bp = 90; r.right = 1;
        minmax.push_back(pos);
      }
      else r.kind = 0;
      return r;
    }
    if (t != Y_NAME) return r;
    const char* w = lo();
    static const char* mn[] = {"eq", "ne", "lt", "le", "gt", "ge"};
    for (int i = 0; i < 6; ++i) {
      if (!std::strcmp(w, mn[i])) {
        r.kind = 2;
        r.op = i;
        r.bp = 40;
        if (ty(1) == Y_OP && !std::strcmp(val(1), ":")) {
          r.colon = 1;
          r.ntok = 2;
        }
        return r;
      }
    }
    r.kind = 1;
    if (!std::strcmp(w, "or")) { r.op = O_OR; r.bp = 10; }
    else if (!std::strcmp(w, "and")) { r.op = O_AND; r.bp = 20; }
    else if (!std::strcmp(w, "min")) { r.op = O_MIN; r.bp = 90; r.right = 1; }
    else if (!std::strcmp(w, "max")) { r.op = O_MAX; r.bp = 90; r.right = 1; }
    else if (!std::strcmp(w, "in")) { r.kind = 3; r.bp = 50; }
    else if (!std::strcmp(w, "not") && ty(1) == Y_NAME && !std::strcmp(lo(1), "in")) {
      r.kind = 3; r.bp = 50; r.ntok = 2; r.negate = 1;
    }
    else r.kind = 0;
    return r;
  }

  // parse_constant() (IN list items)
  int constant() {
    Node x;
    x.line = tk_line();
    if (is_op("-") || is_op("+")) {
      x.sgn = is_op("-") ? -1 : 1;
      ++pos;
      if (ty() != Y_NUM) throw Fail();
    }
    int t = ty();
    x.tok = pos;
    if (t == Y_NUM) {
      x.kind = K_NUM;
      ++pos;
      return add(std::move(x));
    }
    if (t == Y_STR) {
      x.kind = K_STR;
      ++pos;
      return add(std::move(x));
    }
    if (t == Y_DATE || t == Y_TIME || t == Y_DATETIME) {
      x.kind = K_DT;
      x.flag = 1;  // no check of the value (as parse_constant())
      ++pos;
      return add(std::move(x));
    }
    if (t == Y_DOT && ty(1) == Y_NAME && adjacent(0, 1)) {
      const char* v = val(1);
      if (std::strlen(v) == 1 &&
          ((v[0] >= 'A' && v[0] <= 'Z') || (v[0] >= 'a' && v[0] <= 'z') || v[0] == '_')) {
        x.kind = K_MISSING;
        x.flag = 2;
        x.tok = pos + 1;
        pos += 2;
        return add(std::move(x));
      }
    }
    if (t == Y_MISSING || t == Y_DOT) {
      x.kind = K_MISSING;
      x.flag = t == Y_DOT ? 1 : 0;
      ++pos;
      return add(std::move(x));
    }
    throw Fail();
  }

  // parse_in_list() after IN / NOT IN
  int in_list(int lhs, int negate, int line) {
    if (ty() == Y_NAME || (is_op(":") && ty(1) == Y_NAME)) throw Fail();
    if (is_op(":")) throw Fail();
    if (ty() != Y_LPAREN) throw Fail();
    ++pos;
    Node x;
    x.kind = K_IN;
    x.flag = negate;
    x.line = line;
    x.kids.push_back(lhs);
    for (;;) {
      if (ty() == Y_RPAREN) {
        ++pos;
        break;
      }
      if (ty() == Y_COMMA) {
        ++pos;
        continue;
      }
      int item = constant();
      if (is_op(":")) {
        ++pos;
        int to = constant();
        if (nodes[item].kind != K_NUM || nodes[to].kind != K_NUM) throw Fail();
        Node r;
        r.kind = K_RANGE;
        r.tok = nodes[item].tok;
        r.sgn = nodes[item].sgn;
        r.tok2 = nodes[to].tok;
        r.sgn2 = nodes[to].sgn;
        item = add(std::move(r));
      }
      x.kids.push_back(item);
    }
    return add(std::move(x));
  }

  int call() {
    Node x;
    x.kind = K_CALL;
    x.tok = pos;
    x.line = tk_line();
    x.col = tk_col();
    const char* nm = lo();
    if (!std::strcmp(nm, "put") || !std::strcmp(nm, "input")) throw Fail();
    pos += 2;
    if (ty() == Y_RPAREN) {
      ++pos;
      return add(std::move(x));
    }
    for (;;) {
      if (is_kw("of") && ty(1) == Y_NAME) throw Fail();
      if (ty() == Y_COMMA || ty() == Y_RPAREN) {
        Node o;
        o.kind = K_OMITTED;
        o.line = x.line;
        x.kids.push_back(add(std::move(o)));
      } else {
        x.kids.push_back(expr(1));
      }
      if (ty() == Y_COMMA) {
        ++pos;
        continue;
      }
      if (ty() != Y_RPAREN) throw Fail();
      ++pos;
      break;
    }
    return add(std::move(x));
  }

  int array_ref() {
    Node x;
    x.kind = K_ARRAY;
    x.tok = pos;
    x.line = tk_line();
    int close = ty(1) == Y_LPAREN ? Y_RPAREN : Y_RBRACE;
    pos += 2;
    if (is_op("*")) throw Fail();
    x.kids.push_back(expr(1));
    while (ty() == Y_COMMA) {
      ++pos;
      x.kids.push_back(expr(1));
    }
    if (ty() != close) throw Fail();
    ++pos;
    return add(std::move(x));
  }

  // One operand step: a node id (>= 0), or -1 after pushing frames.
  int prefix_step(std::vector<Frame>& stk) {
    int t = ty();
    int ln = tk_line(), cl = tk_col();
    Node x;
    x.line = ln;
    x.col = cl;
    x.tok = pos;
    switch (t) {
      case Y_NUM: x.kind = K_NUM; ++pos; return add(std::move(x));
      case Y_STR: x.kind = K_STR; ++pos; return add(std::move(x));
      case Y_DATE:
      case Y_TIME:
      case Y_DATETIME: x.kind = K_DT; ++pos; return add(std::move(x));
      case Y_MISSING: x.kind = K_MISSING; ++pos; return add(std::move(x));
      case Y_LPAREN: {
        ++pos;
        ++n_paren;
        Frame f;
        f.t = 'P';
        stk.push_back(f);
        Frame e;
        e.t = 'E';
        e.start = pos;
        e.min_bp = 1;
        stk.push_back(e);
        return -1;
      }
      case Y_OP: {
        const char* v = val();
        int op;
        if (!std::strcmp(v, "-")) op = O_MINUS;
        else if (!std::strcmp(v, "+")) op = O_PLUS;
        else if (!std::strcmp(v, "^")) op = O_NOT;
        else throw Fail();
        ++pos;
        push_unary(stk, op, ln, cl, true);
        return -1;
      }
      case Y_NAME: return name_primary(stk);
      default: throw Fail();
    }
  }

  void push_unary(std::vector<Frame>& stk, int op, int ln, int cl, bool has_col) {
    Frame u;
    u.t = 'U';
    u.op = op;
    u.line = ln;
    u.col = cl;
    u.has_col = has_col;
    stk.push_back(u);
    Frame e;
    e.t = 'E';
    e.start = pos;
    e.min_bp = 90;
    stk.push_back(e);
  }

  int name_primary(std::vector<Frame>& stk) {
    const char* w = lo();
    int ln = tk_line(), cl = tk_col();
    int t1 = ty(1);
    if (!std::strcmp(w, "not") && t1 != Y_SEMI && t1 != Y_RPAREN && t1 != Y_COMMA &&
        t1 != Y_EOF) {
      ++pos;
      push_unary(stk, O_NOT, ln, cl, false);
      return -1;
    }
    if ((!std::strcmp(w, "first") || !std::strcmp(w, "last")) && t1 == Y_DOT &&
        ty(2) == Y_NAME && adjacent(0, 1) && adjacent(1, 2)) {
      Node x;
      x.kind = K_VAR;
      x.flag = 1;
      x.tok = pos;
      x.line = ln;
      pos += 3;
      return add(std::move(x));
    }
    if (t1 == Y_DOT && adjacent(0, 1)) throw Fail();
    if (!std::strcmp(w, "_new_")) throw Fail();
    if (t1 == Y_LBRACE || (t1 == Y_LPAREN && in_arrays(w))) return array_ref();
    if (t1 == Y_LPAREN) return call();
    Node x;
    x.kind = K_VAR;
    x.tok = pos;
    x.line = ln;
    x.col = cl;
    ++pos;
    return add(std::move(x));
  }

  // pratt_run(p, min_bp, prefix_only = FALSE)
  int expr(int min_bp) {
    if (++depth > 2000) throw Fail();
    std::vector<Frame> stk;
    stk.reserve(16);
    Frame e0;
    e0.t = 'E';
    e0.start = pos;
    e0.min_bp = min_bp;
    stk.push_back(e0);
    bool operand = true;
    int v = -1;
    for (;;) {
      if (operand) {
        int r = prefix_step(stk);
        if (r >= 0) {
          v = r;
          operand = false;
        }
        continue;
      }
      if (stk.empty()) {
        --depth;
        return v;
      }
      size_t ti = stk.size() - 1;
      if (stk[ti].t == 'P') {
        if (ty() != Y_RPAREN) throw Fail();
        ++pos;
        stk.pop_back();
        continue;
      }
      if (stk[ti].t == 'U') {
        Node x;
        x.kind = K_UNARY;
        x.op = stk[ti].op;
        x.line = stk[ti].line;
        x.col = stk[ti].has_col ? stk[ti].col : NA_INTEGER;
        x.flag = stk[ti].has_col ? 0 : 1;
        x.kids.push_back(v);
        v = add(std::move(x));
        stk.pop_back();
        continue;
      }
      int start = stk[ti].start;
      if (!stk[ti].have_lhs) {
        span(v, start);
        stk[ti].lhs = v;
        stk[ti].have_lhs = true;
      } else {
        Info inf = stk[ti].pend;
        int lhs = stk[ti].lhs;
        if (inf.kind == 2) {
          int nd;
          if (stk[ti].last_cmp && nodes[lhs].kind == K_COMPARE) {
            Node c;
            c.kind = K_CHAIN;
            c.ops.push_back(nodes[lhs].op * 2 + nodes[lhs].flag);
            c.ops.push_back(inf.op * 2 + inf.colon);
            c.kids.push_back(nodes[lhs].kids[0]);
            c.kids.push_back(nodes[lhs].kids[1]);
            c.kids.push_back(v);
            c.line = nodes[lhs].line;
            nd = add(std::move(c));
          } else if (stk[ti].last_cmp && nodes[lhs].kind == K_CHAIN) {
            if (inf.colon) throw Fail();
            for (int o : nodes[lhs].ops) {
              if (o % 2) throw Fail();
            }
            nodes[lhs].ops.push_back(inf.op * 2);
            nodes[lhs].kids.push_back(v);
            nd = lhs;
          } else {
            Node c;
            c.kind = K_COMPARE;
            c.op = inf.op;
            c.flag = inf.colon;
            c.line = stk[ti].pend_line;
            c.kids.push_back(lhs);
            c.kids.push_back(v);
            nd = add(std::move(c));
          }
          span(nd, start);
          stk[ti].lhs = nd;
          stk[ti].last_cmp = true;
        } else {
          Node b;
          b.kind = K_BINARY;
          b.op = inf.op;
          b.line = stk[ti].pend_line;
          b.col = stk[ti].pend_col;
          b.kids.push_back(lhs);
          b.kids.push_back(v);
          int nd = add(std::move(b));
          span(nd, start);
          stk[ti].lhs = nd;
        }
        stk[ti].cond_bp = -1;
        stk[ti].has_pend = false;
      }
      for (;;) {
        Info inf = peek_infix();
        if (inf.kind == 0 || inf.bp < stk[ti].min_bp) break;
        if (stk[ti].cond_bp >= 0 && inf.bp > stk[ti].cond_bp) throw Fail();
        int ln = tk_line(), cl = tk_col();
        pos += inf.ntok;
        if (inf.kind == 1 || inf.kind == 2) {
          if (inf.kind == 1) stk[ti].last_cmp = false;
          stk[ti].pend = inf;
          stk[ti].has_pend = true;
          stk[ti].pend_line = ln;
          stk[ti].pend_col = cl;
          break;
        }
        stk[ti].last_cmp = false;
        int nd = in_list(stk[ti].lhs, inf.negate, ln);
        span(nd, start);
        stk[ti].lhs = nd;
        stk[ti].cond_bp = inf.bp;
      }
      if (stk[ti].has_pend) {
        Info inf = stk[ti].pend;
        Frame e;
        e.t = 'E';
        e.start = pos;
        e.min_bp = (inf.kind == 1 && inf.right) ? inf.bp : inf.bp + 1;
        stk.push_back(e);
        operand = true;
        continue;
      }
      v = stk[ti].lhs;
      stk.pop_back();
    }
  }
};

int node_slot_list(int kind) {
  switch (kind) {
    case K_CHAIN: return S_ARGS;
    case K_CALL: return S_ARGS;
    case K_ARRAY: return S_INDEX;
    default: return S_ITEMS;
  }
}

}  // namespace
