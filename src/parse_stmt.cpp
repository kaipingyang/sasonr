// The DATA step statement parser, compiled: the statements of
// parse_statement_body() in R/parse_datastep.R that the C++ parser covers,
// over the parser's token table, producing the node-table rows (spec 17) of
// whole statements in pre-order, wrapper rows included, as ast_stmt_rows()
// lays them out.
//
// parse_stmt_cpp() parses consecutive statements of a DATA step from token
// `pos` until the end of the step (end of the tokens, RUN;, a DATA or PROC
// statement) or until a statement it does not cover. A statement is taken
// whole or not at all: anything not covered inside it (a statement form, an
// expression form the expression parser declines, a syntax error, END outside
// a DO or SELECT group, RUN inside a group) stops the batch before that
// statement, without a condition, and the R parser parses it from its first
// token. Covered: the null statement, assignments and sum statements to a
// variable, IF-THEN/ELSE and the subsetting IF, DO groups (block, WHILE,
// UNTIL, OVER, iterative with TO/BY/WHILE/UNTIL, value lists), SELECT groups,
// LEAVE, CONTINUE, DELETE, STOP, RETURN, OUTPUT, BY, KEEP, DROP and LENGTH.
#include "parse_core.h"

namespace {

// statement and wrapper kinds (the codes of cstmt_kinds in R)
enum {
  K_S_NULL = 20, K_S_ASSIGN, K_S_SUM, K_S_IF, K_S_SUBSET_IF, K_S_DO, K_S_SELECT,
  K_S_LEAVE, K_S_CONTINUE, K_S_DELETE, K_S_STOP, K_S_RETURN, K_S_OUTPUT, K_S_BY,
  K_S_KEEP, K_S_DROP, K_S_LENGTH,
  K_W_WHEN = 40, K_W_WHILE_UNTIL, K_TVAR
};

// statement slots (after S_INDEX)
enum {
  S_TARGET = 7, S_VALUE, S_COND, S_THEN, S_ELSE, S_FROM, S_TO, S_BY, S_VALUES,
  S_WHILE_UNTIL, S_BODY, S_EXPR, S_WHENS, S_OTHERWISE
};

// DO forms (flag of a DO node)
enum { D_BLOCK = 0, D_WHILE, D_UNTIL, D_OVER, D_ITER, D_LIST };

const int END_STMT = -2;

struct SP : P {
  int sdepth = 0;

  int mk(int kind, int ln) {
    Node x;
    x.kind = kind;
    x.line = ln;
    return add(std::move(x));
  }
  void kid(int id, int c, int slot, int ps) {
    Node& x = nodes[id];
    x.kids.push_back(c);
    x.ks.push_back(slot);
    x.kp.push_back(ps);
  }
  void semi() {
    if (ty() != Y_SEMI) throw Fail();
    ++pos;
  }
  int ex() {
    depth = 0;
    return expr(1);
  }

  // parse_varlist_item(): payload code and token
  void varitem(int id) {
    int nm = pos;
    int code;
    if (ty(1) == Y_LBRACE && is_op("*", 2) && ty(3) == Y_RBRACE) {
      pos += 4;
      code = 0;
    } else if (is_op("-", 1) && is_op("-", 2) && ty(3) == Y_NAME) {
      pos += 4;
      code = 1;
    } else if (is_op("-", 1) && ty(2) == Y_NAME) {
      pos += 3;
      code = 2;
    } else if (is_op(":", 1) && adjacent(0, 1)) {
      pos += 2;
      code = 3;
    } else {
      const char* w = lo();
      code = (!std::strcmp(w, "_numeric_") || !std::strcmp(w, "_character_") ||
              !std::strcmp(w, "_all_"))
                 ? 4
                 : 5;
      ++pos;
    }
    Node& x = nodes[id];
    x.pay.push_back(code);
    x.pay.push_back(nm);
  }

  // One statement (parse_statement() with its frames); END_STMT for END.
  // (a nested IF-THEN DO is two statement levels; the limit is that of the
  // expression parser, so the R parser takes over only far beyond real code)
  int stmt() {
    if (++sdepth > 2000) throw Fail();
    int start = pos;
    int ln = tk_line();
    int id = st_body(ln);
    if (id >= 0) {
      Node& x = nodes[id];
      x.sp1 = start;
      x.sp2 = start > pos - 1 ? start : pos - 1;
    }
    --sdepth;
    return id;
  }

  int st_body(int ln) {
    int t = ty();
    if (t == Y_SEMI) {
      ++pos;
      return mk(K_S_NULL, ln);
    }
    if (t != Y_NAME) throw Fail();
    const char* w = lo();
    if (is_op("=", 1)) return assign(ln);
    if (!std::strcmp(w, "substr") && ty(1) == Y_LPAREN) throw Fail();
    if (ty(1) == Y_LBRACE || (ty(1) == Y_LPAREN && in_arrays(w))) throw Fail();
    if (is_op("+", 1) && std::strcmp(w, "put") && std::strcmp(w, "input")) {
      return sum(ln);
    }
    if (ty(1) == Y_DOT) throw Fail();
    if (!std::strcmp(w, "if")) return if_st(ln);
    if (!std::strcmp(w, "do")) return do_st(ln);
    if (!std::strcmp(w, "end")) {
      ++pos;
      semi();
      return END_STMT;
    }
    if (!std::strcmp(w, "select")) return select_st(ln);
    static const char* simple[] = {"leave", "continue", "delete", "stop", "return"};
    static const int simple_k[] = {K_S_LEAVE, K_S_CONTINUE, K_S_DELETE, K_S_STOP,
                                   K_S_RETURN};
    for (int i = 0; i < 5; ++i) {
      if (!std::strcmp(w, simple[i])) {
        ++pos;
        semi();
        return mk(simple_k[i], ln);
      }
    }
    if (!std::strcmp(w, "output")) {
      ++pos;
      int id = mk(K_S_OUTPUT, ln);
      nodes[id].tok = pos;
      while (ty() == Y_NAME) ++pos;
      nodes[id].tok2 = pos - 1;
      semi();
      return id;
    }
    if (!std::strcmp(w, "by")) return by_st(ln);
    if (!std::strcmp(w, "keep") || !std::strcmp(w, "drop")) {
      int id = mk(!std::strcmp(w, "keep") ? K_S_KEEP : K_S_DROP, ln);
      ++pos;
      while (ty() == Y_NAME) varitem(id);
      semi();
      return id;
    }
    if (!std::strcmp(w, "length")) return length_st(ln);
    throw Fail();
  }

  int target(int ln) {
    int v = mk(K_TVAR, ln);
    nodes[v].tok = pos;
    ++pos;
    return v;
  }

  int assign(int ln) {
    int id = mk(K_S_ASSIGN, ln);
    int tv = target(ln);
    kid(id, tv, S_TARGET, 0);
    if (!is_op("=")) throw Fail();
    ++pos;
    int v = ex();
    kid(id, v, S_VALUE, 0);
    if (ty() == Y_NAME && pos > 1 && type[pos - 2] == Y_NUM) throw Fail();
    semi();
    return id;
  }

  int sum(int ln) {
    int id = mk(K_S_SUM, ln);
    nodes[id].col = tk_col();
    int tv = mk(K_TVAR, ln);
    nodes[tv].tok = pos;
    kid(id, tv, S_TARGET, 0);
    pos += 2;
    int v = ex();
    kid(id, v, S_VALUE, 0);
    semi();
    return id;
  }

  // THEN, ELSE, WHEN and OTHERWISE take one statement, never END.
  int branch() {
    int s = stmt();
    if (s == END_STMT) throw Fail();
    return s;
  }

  int if_st(int ln) {
    ++pos;
    int c = ex();
    if (ty() == Y_SEMI) {
      ++pos;
      int id = mk(K_S_SUBSET_IF, ln);
      kid(id, c, S_COND, 0);
      return id;
    }
    if (!is_kw("then")) throw Fail();
    ++pos;
    int id = mk(K_S_IF, ln);
    kid(id, c, S_COND, 0);
    int th = branch();
    kid(id, th, S_THEN, 0);
    if (is_kw("else") && !is_op("=", 1)) {
      ++pos;
      int el = branch();
      kid(id, el, S_ELSE, 0);
    }
    return id;
  }

  // parse_while_until(): a wrapper node with the condition
  int while_until() {
    int w = mk(K_W_WHILE_UNTIL, NA_INTEGER);
    nodes[w].tok = pos;
    ++pos;
    if (ty() != Y_LPAREN) throw Fail();
    ++pos;
    int c = ex();
    kid(w, c, S_COND, 0);
    if (ty() != Y_RPAREN) throw Fail();
    ++pos;
    return w;
  }

  int do_st(int ln) {
    ++pos;
    int id = mk(K_S_DO, ln);
    if (ty() == Y_SEMI) {
      ++pos;
      nodes[id].flag = D_BLOCK;
    } else if ((is_kw("while") || is_kw("until")) && ty(1) == Y_LPAREN) {
      nodes[id].flag = is_kw("while") ? D_WHILE : D_UNTIL;
      ++pos;
      ++pos;
      int c = ex();
      kid(id, c, S_COND, 0);
      if (ty() != Y_RPAREN) throw Fail();
      ++pos;
      semi();
    } else if (is_kw("over") && ty(1) == Y_NAME && ty(2) == Y_SEMI) {
      nodes[id].flag = D_OVER;
      nodes[id].tok = pos + 1;
      pos += 3;
    } else {
      if (!(ty() == Y_NAME && is_op("=", 1))) throw Fail();
      nodes[id].tok = pos;
      pos += 2;
      int first = ex();
      if (is_kw("to")) {
        nodes[id].flag = D_ITER;
        kid(id, first, S_FROM, 0);
        ++pos;
        int to = ex();
        kid(id, to, S_TO, 0);
        if (is_kw("by")) {
          ++pos;
          int b = ex();
          kid(id, b, S_BY, 0);
        }
        if (is_kw("while") || is_kw("until")) {
          int w = while_until();
          kid(id, w, S_WHILE_UNTIL, 0);
        }
        if (ty() == Y_COMMA) throw Fail();
        semi();
      } else {
        if (is_kw("by")) throw Fail();
        nodes[id].flag = D_LIST;
        int k = 1;
        kid(id, first, S_VALUES, k);
        while (ty() == Y_COMMA) {
          ++pos;
          int v = ex();
          kid(id, v, S_VALUES, ++k);
          if (is_kw("to")) throw Fail();
        }
        if (is_kw("while") || is_kw("until")) throw Fail();
        semi();
      }
    }
    // the body up to END
    int k = 0;
    for (;;) {
      if (pos > n) throw Fail();
      if (is_kw("run") && ty(1) == Y_SEMI) throw Fail();
      int s = stmt();
      if (s == END_STMT) break;
      kid(id, s, S_BODY, ++k);
    }
    return id;
  }

  int select_st(int ln) {
    ++pos;
    int id = mk(K_S_SELECT, ln);
    if (ty() == Y_LPAREN) {
      ++pos;
      int e = ex();
      kid(id, e, S_EXPR, 0);
      if (ty() != Y_RPAREN) throw Fail();
      ++pos;
    }
    semi();
    int nw = 0;
    bool has_other = false;
    for (;;) {
      if (is_kw("when") && ty(1) == Y_LPAREN) {
        if (has_other) throw Fail();
        int w = mk(K_W_WHEN, tk_line());
        pos += 2;
        int k = 1;
        kid(w, ex(), S_VALUES, k);
        while (ty() == Y_COMMA) {
          ++pos;
          int v = ex();
          kid(w, v, S_VALUES, ++k);
        }
        if (ty() != Y_RPAREN) throw Fail();
        ++pos;
        int b = branch();
        kid(w, b, S_BODY, 0);
        kid(id, w, S_WHENS, ++nw);
      } else if (is_kw("otherwise") && !is_op("=", 1)) {
        ++pos;
        if (has_other) throw Fail();
        int b = branch();
        kid(id, b, S_OTHERWISE, 0);
        has_other = true;
      } else if (is_kw("end") && ty(1) == Y_SEMI) {
        nodes[id].tok = pos;
        pos += 2;
        break;
      } else {
        throw Fail();
      }
    }
    nodes[id].flag = has_other ? 1 : 0;
    return id;
  }

  int by_st(int ln) {
    ++pos;
    int id = mk(K_S_BY, ln);
    nodes[id].tok = pos;
    int nv = 0;
    while (ty() == Y_NAME) {
      const char* w = lo();
      if (!std::strcmp(w, "notsorted") || !std::strcmp(w, "groupformat")) throw Fail();
      if (std::strcmp(w, "descending")) ++nv;
      ++pos;
    }
    nodes[id].tok2 = pos - 1;
    semi();
    if (nv == 0) throw Fail();
    return id;
  }

  // LENGTH: payload (code, token) pairs, codes 0-5 a varlist entry (varitem()), 10 a
  // character length, 11 a numeric length
  int length_st(int ln) {
    ++pos;
    int id = mk(K_S_LENGTH, ln);
    int cur = 0;
    for (;;) {
      int t = ty();
      if (t == Y_SEMI) break;
      if (t == Y_NAME) {
        if (!std::strcmp(lo(), "default") && is_op("=", 1)) throw Fail();
        varitem(id);
        ++cur;
        continue;
      }
      if (is_op("$")) {
        ++pos;
        if (ty() != Y_NUM) throw Fail();
        nodes[id].pay.push_back(10);
        nodes[id].pay.push_back(pos);
        ++pos;
        cur = 0;
        continue;
      }
      if (t == Y_NUM) {
        nodes[id].pay.push_back(11);
        nodes[id].pay.push_back(pos);
        ++pos;
        cur = 0;
        continue;
      }
      throw Fail();
    }
    if (cur > 0) throw Fail();
    semi();
    return id;
  }

  // slot and position of child i of node x
  static void child_slot(const Node& x, int i, int& s, int& q) {
    if (x.kind >= K_S_NULL) {
      s = x.ks[i];
      q = x.kp[i];
      return;
    }
    switch (x.kind) {
      case K_UNARY: s = S_ARG; q = 0; break;
      case K_BINARY:
      case K_COMPARE: s = i == 0 ? S_LHS : S_RHS; q = 0; break;
      case K_IN:
        if (i == 0) { s = S_LHS; q = 0; } else { s = S_ITEMS; q = i; }
        break;
      default: s = node_slot_list(x.kind); q = i + 1;
    }
  }
};

bool step_end(const SP& p) {
  if (p.pos > p.n) return true;
  if (p.is_kw("run") && p.ty(1) == Y_SEMI) return true;
  if ((p.is_kw("data") || p.is_kw("proc")) && !(p.is_op("=", 1) || p.is_op("+", 1))) {
    return true;
  }
  return false;
}

}  // namespace

// The statements of a DATA step from token `pos` (1-based), as many as the
// compiled parser covers (see above). Arguments as parse_expr_cpp(). Returns
// the rows of the statements in pre-order (`stmt`: the statement of the row;
// `parent`: the row's parent within the batch, 0 for a statement), per
// statement its first token (`st_start`), the position after it (`st_end`)
// the number of parentheses opened so far (`st_paren`) and of the `<>` read as
// MAX so far (`st_minmax`, their token positions in `minmax`).
[[cpp11::register]]
list parse_stmt_cpp(integers type, SEXP value, SEXP low, integers line, integers col,
                    int pos, SEXP arrays) {
  using namespace cpp11::literals;
  SP p;
  p.type = INTEGER(type);
  p.value = value;
  p.low = low;
  p.line = INTEGER(line);
  p.col = INTEGER(col);
  p.n = (int)type.size();
  p.pos = pos;
  p.arrays = arrays;
  std::vector<int> roots, st_start, st_end, st_paren, st_minmax;
  while (p.n > 0 && !step_end(p)) {
    int start = p.pos;
    size_t keep = p.nodes.size();
    size_t keep_mm = p.minmax.size();
    int paren = p.n_paren;
    int id;
    try {
      p.sdepth = 0;
      id = p.stmt();
      if (id == END_STMT) throw Fail();
    } catch (Fail&) {
      p.pos = start;
      p.nodes.resize(keep);
      p.minmax.resize(keep_mm);
      p.n_paren = paren;
      break;
    }
    roots.push_back(id);
    st_start.push_back(start);
    st_end.push_back(p.pos);
    st_paren.push_back(p.n_paren);
    st_minmax.push_back((int)p.minmax.size());
  }
  // pre-order rows (explicit stack)
  std::vector<int> order, stn, par, slot, ppos, dep;
  for (size_t r = 0; r < roots.size(); ++r) {
    std::vector<int> s_id{roots[r]}, s_par{0}, s_slot{S_ROOT}, s_pos{0}, s_dep{1};
    while (!s_id.empty()) {
      int id = s_id.back(), pr = s_par.back(), sl = s_slot.back(), ps = s_pos.back(),
          dp = s_dep.back();
      s_id.pop_back();
      s_par.pop_back();
      s_slot.pop_back();
      s_pos.pop_back();
      s_dep.pop_back();
      order.push_back(id);
      stn.push_back((int)r + 1);
      par.push_back(pr);
      slot.push_back(sl);
      ppos.push_back(ps);
      dep.push_back(dp);
      int row = (int)order.size();
      const Node& x = p.nodes[id];
      if (x.kind == K_RANGE) continue;
      int k = (int)x.kids.size();
      for (int i = k - 1; i >= 0; --i) {
        int s, q;
        SP::child_slot(x, i, s, q);
        s_id.push_back(x.kids[i]);
        s_par.push_back(row);
        s_slot.push_back(s);
        s_pos.push_back(q);
        s_dep.push_back(dp + 1);
      }
    }
  }
  int n = (int)order.size();
  writable::integers o_stmt(n), o_par(n), o_slot(n), o_pos(n), o_dep(n), o_size(n),
      o_kind(n), o_tok(n), o_tok2(n), o_flag(n), o_sgn(n), o_sgn2(n), o_op(n), o_line(n),
      o_col(n), o_sp1(n), o_sp2(n), o_nops(n), o_npay(n), o_nkid(n);
  std::vector<int> size(n, 1);
  for (int r = n - 1; r >= 0; --r) {
    if (par[r] > 0) size[par[r] - 1] += size[r];
  }
  writable::integers o_ops, o_pay;
  for (int r = 0; r < n; ++r) {
    const Node& x = p.nodes[order[r]];
    o_stmt[r] = stn[r];
    o_par[r] = par[r];
    o_slot[r] = slot[r];
    o_pos[r] = ppos[r];
    o_dep[r] = dep[r];
    o_size[r] = size[r];
    o_kind[r] = x.kind;
    o_tok[r] = x.tok;
    o_tok2[r] = x.tok2;
    o_flag[r] = x.flag;
    o_sgn[r] = x.sgn;
    o_sgn2[r] = x.sgn2;
    o_op[r] = x.op;
    o_line[r] = x.line;
    o_col[r] = x.col;
    o_sp1[r] = x.sp1;
    o_sp2[r] = x.sp2;
    o_nops[r] = (int)x.ops.size();
    o_npay[r] = (int)x.pay.size();
    o_nkid[r] = x.kind == K_RANGE ? 0 : (int)x.kids.size();
    for (int o : x.ops) o_ops.push_back(o);
    for (int o : x.pay) o_pay.push_back(o);
  }
  writable::integers o_start(st_start.begin(), st_start.end()),
      o_end(st_end.begin(), st_end.end()), o_paren(st_paren.begin(), st_paren.end()),
      o_nmm(st_minmax.begin(), st_minmax.end()), o_mm(p.minmax.begin(), p.minmax.end());
  return writable::list({
      "n_stmt"_nm = writable::integers({(int)roots.size()}), "st_start"_nm = o_start,
      "st_end"_nm = o_end, "st_paren"_nm = o_paren,
      "st_minmax"_nm = o_nmm, "minmax"_nm = o_mm, "stmt"_nm = o_stmt,
      "parent"_nm = o_par, "slot"_nm = o_slot, "pos_in"_nm = o_pos, "depth"_nm = o_dep,
      "size"_nm = o_size, "kind"_nm = o_kind, "tok"_nm = o_tok, "tok2"_nm = o_tok2,
      "flag"_nm = o_flag, "sgn"_nm = o_sgn, "sgn2"_nm = o_sgn2, "op"_nm = o_op,
      "line"_nm = o_line, "col"_nm = o_col, "sp1"_nm = o_sp1, "sp2"_nm = o_sp2,
      "nops"_nm = o_nops, "ops"_nm = o_ops, "npay"_nm = o_npay, "pay"_nm = o_pay,
      "nkid"_nm = o_nkid});
}
