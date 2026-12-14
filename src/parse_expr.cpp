// The DATA step expression parser (Pratt), compiled: the same grammar as
// parse_expr() in R/parse_expr.R, over the parser's token table, producing
// node-table rows (spec 17) in pre-order.
//
// Scope: the expressions of DATA step statements outside WHERE: constants,
// variables, FIRST./LAST., function calls, array references, prefix and infix
// operators, comparison chains and IN lists. Anything else -- WHERE context,
// date/time constants in an IN range, OF lists, PUT/INPUT, component objects,
// hexadecimal constants, macro tokens -- and every syntax error make the
// function return ok = FALSE without a condition: the R parser then parses
// the same expression from the same position and raises what it raises
// today. Numeric values are converted in R (as.numeric(), as before), so the
// rows carry token indices, not values.
#include "parse_core.h"

// One expression from token `pos` (1-based) with binding power `min_bp`.
// `type`: integer token types (see the enum above), `value` / `low`: token
// values and their lower-case forms, `line` / `col`: token positions,
// `arrays`: the names of the arrays declared so far.
[[cpp11::register]]
list parse_expr_cpp(integers type, SEXP value, SEXP low, integers line, integers col,
                    int pos, int min_bp, SEXP arrays) {
  using namespace cpp11::literals;
  P p;
  p.type = INTEGER(type);
  p.value = value;
  p.low = low;
  p.line = INTEGER(line);
  p.col = INTEGER(col);
  p.n = (int)type.size();
  p.pos = pos;
  p.arrays = arrays;
  if (p.n == 0) return writable::list({"ok"_nm = writable::logicals({FALSE})});
  int root;
  try {
    root = p.expr(min_bp);
  } catch (Fail&) {
    return writable::list({"ok"_nm = writable::logicals({FALSE})});
  }
  // pre-order rows (explicit stack)
  std::vector<int> order, par, slot, ppos, dep;
  std::vector<int> stack_id{root}, stack_par{0}, stack_slot{S_ROOT}, stack_pos{1},
      stack_dep{1};
  while (!stack_id.empty()) {
    int id = stack_id.back(), pr = stack_par.back(), sl = stack_slot.back(),
        ps = stack_pos.back(), dp = stack_dep.back();
    stack_id.pop_back();
    stack_par.pop_back();
    stack_slot.pop_back();
    stack_pos.pop_back();
    stack_dep.pop_back();
    order.push_back(id);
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
      switch (x.kind) {
        case K_UNARY: s = S_ARG; q = 0; break;
        case K_BINARY:
        case K_COMPARE: s = i == 0 ? S_LHS : S_RHS; q = 0; break;
        case K_IN:
          if (i == 0) { s = S_LHS; q = 0; } else { s = S_ITEMS; q = i; }
          break;
        default: s = node_slot_list(x.kind); q = i + 1;
      }
      stack_id.push_back(x.kids[i]);
      stack_par.push_back(row);
      stack_slot.push_back(s);
      stack_pos.push_back(q);
      stack_dep.push_back(dp + 1);
    }
  }
  int n = (int)order.size();
  writable::integers o_par(n), o_slot(n), o_pos(n), o_dep(n), o_size(n), o_kind(n),
      o_tok(n), o_tok2(n), o_flag(n), o_sgn(n), o_sgn2(n), o_op(n), o_line(n), o_col(n),
      o_sp1(n), o_sp2(n), o_nops(n);
  std::vector<int> size(n, 1);
  for (int r = n - 1; r >= 1; --r) size[par[r] - 1] += size[r];
  writable::integers o_ops;
  for (int r = 0; r < n; ++r) {
    const Node& x = p.nodes[order[r]];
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
    for (int o : x.ops) o_ops.push_back(o);
  }
  return writable::list({
      "ok"_nm = writable::logicals({TRUE}), "pos"_nm = writable::integers({p.pos}),
      "n_paren"_nm = writable::integers({p.n_paren}),
      "minmax"_nm = writable::integers(p.minmax.begin(), p.minmax.end()), "parent"_nm = o_par,
      "slot"_nm = o_slot, "pos_in"_nm = o_pos, "depth"_nm = o_dep, "size"_nm = o_size,
      "kind"_nm = o_kind, "tok"_nm = o_tok, "tok2"_nm = o_tok2, "flag"_nm = o_flag,
      "sgn"_nm = o_sgn, "sgn2"_nm = o_sgn2, "op"_nm = o_op, "line"_nm = o_line,
      "col"_nm = o_col, "sp1"_nm = o_sp1, "sp2"_nm = o_sp2, "nops"_nm = o_nops,
      "ops"_nm = o_ops});
}
