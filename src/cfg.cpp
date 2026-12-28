// Control-flow graph of an analysed DATA step and the L1/L2/L3 level its
// data-flow facts give.
//
// Input: the analysed statements (`an$stmts`, list AST) and a context list
// prepared in R (dsir_cfg() in R/dsir_facts.R). The lowering builds the basic
// blocks in creation order (B1, B2, ...), with the instructions and
// terminators described at dsir_lower() (R/lower.R), and drops the
// unreachable blocks. The facts (uses/kills of every event, dominators,
// post-dominators, variables carried across rows) and the graph part of the
// level follow the R code this file replaced step by step, so the reasons and
// their order are the same. Field access follows R's `$` (exact name first,
// then a unique partial match) and `[[` (exact) where that code used them.
//
// Output: list(l3, l2, na) (reasons of the graph part), `facts` (the summary
// facts of dsir_facts()), `error` (a message for rlang::abort() in R, else
// absent) and, when asked, `ir` (blocks, loops, LAG/DIF sites and
// unreachable lines as R lists, for dsir_lower()).
#include <cpp11.hpp>
#include <algorithm>
#include <cstring>
#include <string>
#include <unordered_map>
#include <vector>

namespace {

// ---- R values ---------------------------------------------------------------

bool is_list(SEXP x) { return TYPEOF(x) == VECSXP; }

// x$nm: exact match, else the unique partial match (R's `$` on a list)
SEXP dollar(SEXP x, const char* nm) {
  if (!is_list(x)) return R_NilValue;
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  if (names == R_NilValue) return R_NilValue;
  R_xlen_t m = Rf_xlength(x);
  size_t len = std::strlen(nm);
  R_xlen_t hit = -1;
  int partial = 0;
  for (R_xlen_t i = 0; i < m; ++i) {
    SEXP s = STRING_ELT(names, i);
    if (s == NA_STRING) continue;
    const char* c = CHAR(s);
    if (std::strncmp(c, nm, len) == 0) {
      if (c[len] == '\0') return VECTOR_ELT(x, i);
      if (partial++ == 0) hit = i;
    }
  }
  return partial == 1 ? VECTOR_ELT(x, hit) : R_NilValue;
}

// x[[nm]]: exact match
SEXP elt2(SEXP x, const char* nm) {
  if (!is_list(x)) return R_NilValue;
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  if (names == R_NilValue) return R_NilValue;
  R_xlen_t m = Rf_xlength(x);
  for (R_xlen_t i = 0; i < m; ++i) {
    SEXP s = STRING_ELT(names, i);
    if (s != NA_STRING && std::strcmp(CHAR(s), nm) == 0) return VECTOR_ELT(x, i);
  }
  return R_NilValue;
}

// the first string of x ("" when x is not a character vector)
const char* str1(SEXP x) {
  if (TYPEOF(x) != STRSXP || Rf_xlength(x) < 1 || STRING_ELT(x, 0) == NA_STRING) return "";
  return CHAR(STRING_ELT(x, 0));
}
bool str_is(SEXP x, const char* s) {
  return TYPEOF(x) == STRSXP && Rf_xlength(x) == 1 && STRING_ELT(x, 0) != NA_STRING &&
         std::strcmp(CHAR(STRING_ELT(x, 0)), s) == 0;
}
// identical(x, "s") for a plain character scalar
bool identical_str(SEXP x, const char* s) {
  return str_is(x, s) && ATTRIB(x) == R_NilValue;
}
bool node_is(SEXP e, const char* k) { return str_is(dollar(e, "node"), k); }
// isTRUE()
bool is_true(SEXP x) {
  return TYPEOF(x) == LGLSXP && Rf_xlength(x) == 1 && LOGICAL(x)[0] == TRUE;
}
int int_line(SEXP x) {
  if (x == R_NilValue || Rf_xlength(x) < 1) return NA_INTEGER;
  if (TYPEOF(x) == INTSXP || TYPEOF(x) == LGLSXP) return INTEGER(x)[0];
  if (TYPEOF(x) == REALSXP) {
    double v = REAL(x)[0];
    return ISNAN(v) ? NA_INTEGER : static_cast<int>(v);
  }
  return NA_INTEGER;
}

// A list built field by field (names and values), protected by a cpp11
// object while it is open.
struct LB {
  std::vector<const char*> nm;
  std::vector<SEXP> val;
  void add(const char* n, SEXP v) {
    nm.push_back(n);
    val.push_back(v);
  }
  SEXP make() const {
    SEXP x = PROTECT(Rf_allocVector(VECSXP, val.size()));
    SEXP n = PROTECT(Rf_allocVector(STRSXP, val.size()));
    for (size_t i = 0; i < val.size(); ++i) {
      SET_VECTOR_ELT(x, i, val[i]);
      SET_STRING_ELT(n, i, Rf_mkChar(nm[i]));
    }
    Rf_setAttrib(x, R_NamesSymbol, n);
    UNPROTECT(2);
    return x;
  }
};

SEXP mk_int(int v) { return Rf_ScalarInteger(v); }
SEXP mk_str(const std::string& s) { return Rf_mkString(s.c_str()); }

// ---- variable names -----------------------------------------------------------

struct Names {
  std::unordered_map<std::string, int> id;
  std::vector<std::string> s;
  std::vector<cetype_t> enc;
  int of(SEXP ch) {
    std::string k = ch == NA_STRING ? std::string("\x01NA") : std::string(CHAR(ch));
    auto it = id.find(k);
    if (it != id.end()) return it->second;
    int n = static_cast<int>(s.size());
    id.emplace(k, n);
    s.push_back(k);
    enc.push_back(ch == NA_STRING ? CE_NATIVE : Rf_getCharCE(ch));
    return n;
  }
  int of(const std::string& k) {
    auto it = id.find(k);
    if (it != id.end()) return it->second;
    int n = static_cast<int>(s.size());
    id.emplace(k, n);
    s.push_back(k);
    enc.push_back(CE_UTF8);
    return n;
  }
  SEXP chr(int v) const {
    if (s[v] == "\x01NA") return NA_STRING;
    return Rf_mkCharCE(s[v].c_str(), enc[v]);
  }
};

typedef std::vector<int> Vars;

void add_unique(Vars& out, int v) {
  if (std::find(out.begin(), out.end(), v) == out.end()) out.push_back(v);
}
Vars unique_of(const Vars& x) {
  Vars out;
  for (int v : x) add_unique(out, v);
  return out;
}
bool has(const Vars& x, int v) { return std::find(x.begin(), x.end(), v) != x.end(); }

// ---- the lowered step -----------------------------------------------------------

enum Op { OP_ASSIGN, OP_SUM, OP_READ, OP_INPUT, OP_OUTPUT, OP_PUT, OP_CALL, OP_HLOOKUP };
const char* const OP_NAMES[] = {"assign", "sum",  "read", "input",
                                "output", "put",  "call", "hlookup"};
enum Term { T_NONE, T_JUMP, T_BRANCH, T_RETURN, T_DELETE, T_STOP, T_ABORT, T_END };
const char* const TERM_NAMES[] = {"", "jump", "branch", "return", "delete", "stop", "abort",
                                  "end_iteration"};

struct Instr {
  int op;
  SEXP stmt, line, col;
  SEXP target = R_NilValue, expr = R_NilValue;  // assign, sum
  bool substr = false;
  SEXP pos = R_NilValue, len = R_NilValue;  // substr
  int reader = 0;                           // read, input
  SEXP kind = R_NilValue;                   // read
  SEXP items = R_NilValue;                  // input, put
  SEXP targets = R_NilValue;                // output, call
  std::vector<int> index;                   // output (NA_INTEGER for an unknown name)
  SEXP routine = R_NilValue, args = R_NilValue;  // call
};

struct TermR {
  int term = T_NONE;
  SEXP line = R_NilValue;
  SEXP cond = R_NilValue;
  int to = -1, t = -1, f = -1;  // block numbers (0-based)
  bool eof = false;
};

struct Block {
  int loop = 0;  // 0: outside loops
  std::vector<Instr> instrs;
  TermR term;
};

struct Loop {
  int id;
  SEXP kind, var, line;
  int head = -1, body = -1, latch = -1, exit = -1;
};

struct Ctx {
  std::vector<int> loops;  // loop ids, innermost last
  bool in_select = false;
  int select_join = -1;
};

struct Lower {
  std::vector<Block> blocks;
  std::vector<Loop> loops;
  std::vector<cpp11::sexp> keep;  // synthetic nodes
  int cur = 0;
  int reader = 0;
  int n_select = 0;
  std::vector<std::pair<int, int>> starts;  // block, line
  SEXP out_names;
  std::string error;

  SEXP hold(SEXP x) {
    keep.emplace_back(x);
    return x;
  }
  SEXP S(const std::string& x) { return hold(mk_str(x)); }
  SEXP I(int x) { return hold(mk_int(x)); }
  int new_block(int loop) {
    blocks.push_back(Block());
    blocks.back().loop = loop;
    return static_cast<int>(blocks.size()) - 1;
  }
  static int cur_loop(const Ctx& c) { return c.loops.empty() ? 0 : c.loops.back(); }
  Instr& emit(int op, SEXP s) {
    Instr i;
    i.op = op;
    i.stmt = s;
    SEXP l = dollar(s, "line");
    i.line = l == R_NilValue ? hold(Rf_ScalarInteger(NA_INTEGER)) : l;
    SEXP c = dollar(s, "col");
    i.col = c == R_NilValue ? hold(Rf_ScalarInteger(NA_INTEGER)) : c;
    blocks[cur].instrs.push_back(i);
    return blocks[cur].instrs.back();
  }
  TermR& term(int tk, SEXP s) {
    TermR t;
    t.term = tk;
    SEXP l = s == R_NilValue ? R_NilValue : dollar(s, "line");
    t.line = l == R_NilValue ? hold(Rf_ScalarInteger(NA_INTEGER)) : l;
    blocks[cur].term = t;
    return blocks[cur].term;
  }
  void jump(SEXP s, int to) { term(T_JUMP, s).to = to; }
  void branch(SEXP s, SEXP cond, int t, int f) {
    TermR& x = term(T_BRANCH, s);
    x.cond = cond;
    x.t = t;
    x.f = f;
  }
  void transfer(int tk, SEXP s, const Ctx& c, int to = -1) {
    term(tk, s).to = to;
    cur = new_block(cur_loop(c));
  }

  // synthetic nodes
  SEXP syn(std::initializer_list<std::pair<const char*, SEXP>> f) {
    LB b;
    for (auto& p : f) b.add(p.first, p.second);
    return hold(b.make());
  }
  SEXP loop_temp(int k, const std::string& name) {
    return syn({{"node", S("loop_temp")}, {"loop", I(k)}, {"name", S(name)}});
  }
  SEXP var_node(SEXP name) { return syn({{"node", S("var")}, {"name", name}}); }
  void assign(SEXP s, SEXP target, SEXP expr) {
    Instr& i = emit(OP_ASSIGN, s);
    i.target = target;
    i.expr = expr;
  }

  void end_of_input(SEXP s, const Ctx& c) {
    int loop = cur_loop(c);
    int stop_b = new_block(loop);
    int next_b = new_block(loop);
    branch(s, syn({{"node", S("eof")}, {"reader", I(reader)}}), stop_b, next_b);
    blocks[cur].term.eof = true;
    cur = stop_b;
    term(T_STOP, s).eof = true;
    cur = next_b;
  }

  bool fail(const std::string& m) {
    if (error.empty()) error = m;
    return false;
  }

  bool lower_list(SEXP stmts, const Ctx& c) {
    if (!is_list(stmts)) return true;
    R_xlen_t n = Rf_xlength(stmts);
    for (R_xlen_t j = 0; j < n; ++j) {
      if (!lower_stmt(VECTOR_ELT(stmts, j), c)) return false;
    }
    return true;
  }

  bool lower_stmt(SEXP s, const Ctx& c) {
    std::string k = str1(dollar(s, "stmt"));
    static const char* const decl[] = {
        "length", "retain", "array",     "format", "label", "keep",  "drop",
        "rename", "by",     "where",     "null",   "datalines", "informat",
        "attrib", "infile", "file"};
    bool is_decl = false;
    for (const char* d : decl) {
      if (k == d) is_decl = true;
    }
    if (!is_decl) starts.emplace_back(cur, int_line(dollar(s, "line")));
    if (k == "assign") {
      assign(s, dollar(s, "target"), dollar(s, "value"));
    } else if (k == "substr_assign") {
      Instr& i = emit(OP_ASSIGN, s);
      i.target = var_node(dollar(s, "var"));
      i.expr = dollar(s, "value");
      i.substr = true;
      i.pos = dollar(s, "pos");
      i.len = dollar(s, "len");
    } else if (k == "sum") {
      Instr& i = emit(OP_SUM, s);
      i.target = dollar(s, "target");
      i.expr = dollar(s, "value");
    } else if (k == "set" || k == "merge" || k == "update") {
      ++reader;
      Instr& i = emit(OP_READ, s);
      i.reader = reader;
      i.kind = dollar(s, "stmt");
      end_of_input(s, c);
    } else if (k == "input") {
      ++reader;
      Instr& i = emit(OP_INPUT, s);
      i.reader = reader;
      i.items = dollar(s, "items");
      end_of_input(s, c);
    } else if (k == "output") {
      Instr& i = emit(OP_OUTPUT, s);
      i.targets = dollar(s, "targets");
      R_xlen_t no = Rf_xlength(out_names);
      if (Rf_xlength(i.targets) > 0) {
        SEXP tg = i.targets;
        for (R_xlen_t j = 0; j < Rf_xlength(tg); ++j) {
          int hit = NA_INTEGER;
          if (TYPEOF(tg) == STRSXP) {
            for (R_xlen_t q = 0; q < no; ++q) {
              if (STRING_ELT(tg, j) == STRING_ELT(out_names, q) ||
                  std::strcmp(CHAR(STRING_ELT(tg, j)), CHAR(STRING_ELT(out_names, q))) == 0) {
                hit = static_cast<int>(q) + 1;
                break;
              }
            }
          }
          i.index.push_back(hit);
        }
      } else {
        for (R_xlen_t q = 0; q < no; ++q) i.index.push_back(static_cast<int>(q) + 1);
      }
    } else if (k == "put") {
      emit(OP_PUT, s).items = dollar(s, "items");
    } else if (k == "call") {
      Instr& i = emit(OP_CALL, s);
      i.routine = dollar(s, "routine");
      i.args = dollar(s, "args");
      i.targets = dollar(s, "targets");
    } else if (k == "declare") {
      SEXP a = dollar(s, "args");
      R_xlen_t n = is_list(a) ? Rf_xlength(a) : 0;
      SEXP v = hold(Rf_allocVector(VECSXP, n));
      for (R_xlen_t j = 0; j < n; ++j) SET_VECTOR_ELT(v, j, elt2(VECTOR_ELT(a, j), "value"));
      Instr& i = emit(OP_CALL, s);
      i.routine = hold(S("declare"));
      i.args = v;
      i.targets = hold(Rf_allocVector(VECSXP, 0));
    } else if (k == "method") {
      SEXP v = hold(Rf_allocVector(VECSXP, 1));
      SET_VECTOR_ELT(v, 0, dollar(s, "call"));
      Instr& i = emit(OP_CALL, s);
      i.routine = hold(S("method"));
      i.args = v;
      i.targets = hold(Rf_allocVector(VECSXP, 0));
    } else if (k == "hlookup") {
      emit(OP_HLOOKUP, s);
    } else if (k == "if") {
      int loop = cur_loop(c);
      int then_b = new_block(loop);
      SEXP els = elt2(s, "else");
      int else_b = els != R_NilValue ? new_block(loop) : -1;
      int join = new_block(loop);
      branch(s, dollar(s, "cond"), then_b, else_b >= 0 ? else_b : join);
      cur = then_b;
      if (!lower_stmt(dollar(s, "then"), c)) return false;
      jump(s, join);
      if (else_b >= 0) {
        cur = else_b;
        if (!lower_stmt(els, c)) return false;
        jump(s, join);
      }
      cur = join;
    } else if (k == "subset_if") {
      int loop = cur_loop(c);
      int keep_b = new_block(loop);
      int del = new_block(loop);
      branch(s, dollar(s, "cond"), keep_b, del);
      cur = del;
      term(T_DELETE, s);
      cur = keep_b;
    } else if (k == "delete") {
      transfer(T_DELETE, s, c);
    } else if (k == "stop") {
      transfer(T_STOP, s, c);
    } else if (k == "return") {
      transfer(T_RETURN, s, c);
    } else if (k == "leave") {
      int to;
      if (c.in_select) {
        to = c.select_join;
      } else {
        if (c.loops.empty()) return fail("dsir_lower(): LEAVE outside a DO loop or SELECT group");
        to = loops[c.loops.back() - 1].exit;
      }
      transfer(T_JUMP, s, c, to);
    } else if (k == "continue") {
      if (c.loops.empty()) return fail("dsir_lower(): CONTINUE outside a DO loop");
      transfer(T_JUMP, s, c, loops[c.loops.back() - 1].latch);
    } else if (k == "do") {
      return lower_do(s, c);
    } else if (k == "select") {
      return lower_select(s, c);
    } else if (is_decl) {
      // declarative (slots) or step-wide (FILE, INFILE): no instruction
    } else {
      std::string up = k;
      for (auto& ch : up) ch = static_cast<char>(std::toupper(static_cast<unsigned char>(ch)));
      SEXP l = dollar(s, "line");
      std::string ln = "?";
      if (l != R_NilValue && Rf_xlength(l) > 0) {
        int li = int_line(l);
        ln = li == NA_INTEGER ? "NA" : std::to_string(li);
      }
      return fail("dsir_lower(): no lowering for the " + up + " statement (line " + ln + ")");
    }
    return true;
  }

  bool lower_do(SEXP s, const Ctx& c) {
    SEXP kind = dollar(s, "kind");
    if (str_is(kind, "block")) return lower_list(dollar(s, "body"), c);
    int k = static_cast<int>(loops.size()) + 1;
    int outer = cur_loop(c);
    Loop lp;
    lp.id = k;
    lp.kind = kind;
    lp.var = dollar(s, "var");
    lp.line = dollar(s, "line");
    loops.push_back(lp);
    int head, body, latch, exit;
    bool is_iter = str_is(kind, "iter"), is_list_do = str_is(kind, "list");
    if (is_iter || is_list_do) {
      SEXP values = dollar(s, "values");
      R_xlen_t nv = is_list(values) ? Rf_xlength(values) : 0;
      if (is_iter) {
        assign(s, loop_temp(k, "from"), dollar(s, "from"));
        assign(s, loop_temp(k, "to"), dollar(s, "to"));
        SEXP by = dollar(s, "by");
        if (by == R_NilValue) {
          by = syn({{"node", S("num")}, {"value", hold(Rf_ScalarReal(1))}, {"text", S("1")}});
        }
        assign(s, loop_temp(k, "by"), by);
        assign(s, var_node(dollar(s, "var")), loop_temp(k, "from"));
      } else {
        for (R_xlen_t j = 0; j < nv; ++j) {
          assign(s, loop_temp(k, "v" + std::to_string(j + 1)), VECTOR_ELT(values, j));
        }
        assign(s, loop_temp(k, "index"), syn({{"node", S("loop_first")}, {"loop", I(k)}}));
      }
      head = new_block(outer);
      jump(s, head);
      SEXP wu = dollar(s, "while_until");
      SEXP wkind = dollar(wu, "kind");
      bool is_while = identical_str(wkind, "while"), is_until = identical_str(wkind, "until");
      int wtest = is_while ? new_block(outer) : -1;
      body = new_block(k);
      latch = new_block(outer);
      int incr = is_until ? new_block(outer) : latch;
      exit = new_block(outer);
      cur = head;
      branch(
          s, syn({{"node", S("loop_test")}, {"loop", I(k)}, {"kind", kind}}),
          wtest >= 0 ? wtest : body, exit
      );
      if (wtest >= 0) {
        cur = wtest;
        branch(s, dollar(wu, "cond"), body, exit);
      }
      cur = latch;
      if (is_until) branch(s, dollar(wu, "cond"), exit, incr);
      cur = incr;
      SEXP nxt = syn({{"node", S("loop_next")}, {"loop", I(k)}});
      if (is_iter) {
        assign(s, var_node(dollar(s, "var")), nxt);
      } else {
        assign(s, loop_temp(k, "index"), nxt);
      }
      jump(s, head);
      cur = body;
      if (is_list_do) {
        SEXP vals = hold(Rf_allocVector(VECSXP, nv));
        for (R_xlen_t j = 0; j < nv; ++j) {
          SET_VECTOR_ELT(vals, j, loop_temp(k, "v" + std::to_string(j + 1)));
        }
        assign(
            s, var_node(dollar(s, "var")),
            syn({{"node", S("loop_value")}, {"loop", I(k)}, {"values", vals}})
        );
      }
    } else {
      // DO WHILE: test at the top; DO UNTIL: the body runs once before the test
      bool is_while = str_is(kind, "while");
      int test = new_block(outer);
      body = new_block(k);
      exit = new_block(outer);
      jump(s, is_while ? test : body);
      cur = test;
      if (is_while) {
        branch(s, dollar(s, "cond"), body, exit);
      } else {
        branch(s, dollar(s, "cond"), exit, body);
      }
      head = is_while ? test : body;
      latch = test;
      cur = body;
    }
    Loop& l = loops[k - 1];
    l.head = head;
    l.body = body;
    l.latch = latch;
    l.exit = exit;
    Ctx inner = c;
    inner.loops.push_back(k);
    inner.in_select = false;
    if (!lower_list(dollar(s, "body"), inner)) return false;
    jump(s, latch);
    cur = exit;
    return true;
  }

  bool lower_select(SEXP s, const Ctx& c0) {
    int k = ++n_select;
    int loop = cur_loop(c0);
    int join = new_block(loop);
    Ctx c = c0;
    c.in_select = true;
    c.select_join = join;
    SEXP ex = dollar(s, "expr");
    if (ex != R_NilValue) {
      assign(s, syn({{"node", S("select_temp")}, {"select", I(k)}}), ex);
    }
    SEXP whens = dollar(s, "whens");
    R_xlen_t nw = is_list(whens) ? Rf_xlength(whens) : 0;
    for (R_xlen_t j = 0; j < nw; ++j) {
      SEXP w = VECTOR_ELT(whens, j);
      int body = new_block(loop);
      int nxt = new_block(loop);
      branch(
          w,
          syn({{"node", S("when_test")},
               {"select", I(k)},
               {"has_expr", hold(Rf_ScalarLogical(ex != R_NilValue))},
               {"values", dollar(w, "values")}}),
          body, nxt
      );
      cur = body;
      if (!lower_stmt(dollar(w, "body"), c)) return false;
      jump(w, join);
      cur = nxt;
    }
    if (is_true(dollar(s, "has_otherwise"))) {
      if (!lower_stmt(dollar(s, "otherwise"), c)) return false;
    } else {
      transfer(T_ABORT, s, c);
    }
    jump(s, join);
    cur = join;
    return true;
  }
};

std::vector<int> succ_of(const TermR& t) {
  if (t.term == T_JUMP) return {t.to};
  if (t.term == T_BRANCH) {
    if (t.t == t.f) return {t.t};
    return {t.t, t.f};
  }
  return {};
}

// ---- expressions ------------------------------------------------------------------

// expr_children() of classify.R, pushed on `st` last to first
void push_children(SEXP e, std::vector<SEXP>& st) {
  const char* k = str1(dollar(e, "node"));
  SEXP ch[3];
  int n = 0;
  SEXP lst = R_NilValue;
  bool skip_of = false, method = false;
  if (!std::strcmp(k, "unary")) {
    ch[n++] = dollar(e, "arg");
  } else if (!std::strcmp(k, "binary") || !std::strcmp(k, "compare") ||
             !std::strcmp(k, "contains") || !std::strcmp(k, "like")) {
    ch[n++] = dollar(e, "lhs");
    ch[n++] = dollar(e, "rhs");
  } else if (!std::strcmp(k, "chain")) {
    lst = dollar(e, "args");
  } else if (!std::strcmp(k, "in") || !std::strcmp(k, "is_missing")) {
    ch[n++] = dollar(e, "lhs");
  } else if (!std::strcmp(k, "between")) {
    ch[n++] = dollar(e, "lhs");
    ch[n++] = dollar(e, "lo");
    ch[n++] = dollar(e, "hi");
  } else if (!std::strcmp(k, "call")) {
    lst = dollar(e, "args");
    skip_of = true;
  } else if (!std::strcmp(k, "array_ref")) {
    lst = dollar(e, "index");
  } else if (!std::strcmp(k, "method")) {
    lst = dollar(e, "args");
    method = true;
  }
  for (int j = n - 1; j >= 0; --j) st.push_back(ch[j]);
  if (is_list(lst)) {
    for (R_xlen_t j = Rf_xlength(lst) - 1; j >= 0; --j) {
      SEXP a = VECTOR_ELT(lst, j);
      if (skip_of && node_is(a, "of")) continue;
      st.push_back(method ? elt2(a, "value") : a);
    }
  }
}

template <class F>
void walk_expr(SEXP e, F f) {
  std::vector<SEXP> st;
  st.push_back(e);
  while (!st.empty()) {
    SEXP x = st.back();
    st.pop_back();
    if (x == R_NilValue) continue;
    f(x);
    push_children(x, st);
  }
}

void add_strings(Names& nm, SEXP x, Vars& out) {
  if (TYPEOF(x) != STRSXP) return;
  for (R_xlen_t j = 0; j < Rf_xlength(x); ++j) out.push_back(nm.of(STRING_ELT(x, j)));
}

bool has_lag_call(SEXP e) {
  bool found = false;
  walk_expr(e, [&](SEXP x) {
    if (node_is(x, "call") && dollar(x, "lag") != R_NilValue) found = true;
  });
  return found;
}

// ---- facts and level -----------------------------------------------------------------

struct Ev {
  Vars uses, kills, may;
  int op;  // an Op, or EV_BRANCH / EV_END
  const Instr* instr = nullptr;
};
enum { EV_BRANCH = 100, EV_END = 101 };

struct Facts {
  Names nm;
  Lower* L;
  SEXP ctx;
  std::vector<int> ids;      // reachable blocks (block numbers, ascending)
  std::vector<int> pos_of;   // block number -> position in ids (-1: removed)
  int entry = 0;             // position of the entry
  // context
  std::vector<Vars> out_vars;
  std::vector<Vars> reader_kills;
  std::unordered_map<std::string, int> arr_index;
  std::vector<bool> arr_temp;
  std::vector<Vars> arr_elems;
  // per position
  std::vector<std::vector<Ev>> events;
  std::vector<std::vector<int>> succ;
  std::vector<uint64_t> pdom_entry;  // bit set over positions
  std::vector<std::vector<uint64_t>> dom;
  int wds = 0;
  bool has_array_ref = false;
  bool explicit_output = false;
  std::vector<std::pair<int, int>> lags;  // live LAG/DIF sites: id, position
  std::vector<std::vector<char>> reach_memo;
  std::vector<char> reach_done;

  Block& blk(int p) { return L->blocks[ids[p]]; }
  bool in_pdom_entry(int p) const { return (pdom_entry[p / 64] >> (p % 64)) & 1u; }
  bool once(int p) { return in_pdom_entry(p) && blk(p).loop == 0; }

  Vars arr_vars(SEXP name, bool include_temp = true) {
    auto it = arr_index.find(str1(name));
    if (it == arr_index.end()) {
      if (!include_temp) return {};
      return {nm.of(std::string(".ta_") + str1(name))};
    }
    if (arr_temp[it->second]) {
      if (!include_temp) return {};
      return {nm.of(std::string(".ta_") + str1(name))};
    }
    return arr_elems[it->second];
  }

  Vars expr_reads(SEXP e) {
    Vars out;
    walk_expr(e, [&](SEXP x) {
      const char* k = str1(dollar(x, "node"));
      if (!std::strcmp(k, "var")) add_strings(nm, dollar(x, "name"), out);
      if (!std::strcmp(k, "call")) {
        SEXP a = dollar(x, "args");
        if (is_list(a)) {
          for (R_xlen_t j = 0; j < Rf_xlength(a); ++j) {
            SEXP aj = VECTOR_ELT(a, j);
            if (node_is(aj, "of")) add_strings(nm, dollar(aj, "vars"), out);
          }
        }
      }
    });
    return out;
  }

  Vars reads(SEXP e) {
    if (!is_list(e)) return {};
    SEXP node = dollar(e, "node");
    const char* k = node == R_NilValue ? "" : str1(node);
    if (!std::strcmp(k, "loop_test") || !std::strcmp(k, "loop_next")) {
      int lp = int_line(dollar(e, "loop"));
      Vars out;
      if (lp >= 1 && lp <= static_cast<int>(L->loops.size()) &&
          identical_str(L->loops[lp - 1].kind, "iter")) {
        add_strings(nm, L->loops[lp - 1].var, out);
      }
      return out;
    }
    if (!std::strcmp(k, "when_test")) {
      Vars out;
      SEXP v = dollar(e, "values");
      if (is_list(v)) {
        for (R_xlen_t j = 0; j < Rf_xlength(v); ++j) {
          for (int x : reads(VECTOR_ELT(v, j))) add_unique(out, x);
        }
      }
      return out;
    }
    if (!std::strcmp(k, "loop_value") || !std::strcmp(k, "loop_first") ||
        !std::strcmp(k, "loop_temp") || !std::strcmp(k, "select_temp") || !std::strcmp(k, "eof")) {
      return {};
    }
    Vars out = expr_reads(e);
    walk_expr(e, [&](SEXP x) {
      if (node_is(x, "array_ref")) {
        // a public sas_array() read of a temporary array reads its constants,
        // not the row-wise `.ta_` variable
        Vars a = arr_vars(dollar(x, "name"), !is_true(dollar(x, "sas_array")));
        out.insert(out.end(), a.begin(), a.end());
      }
    });
    return unique_of(out);
  }

  void note_arrays(SEXP e) {
    if (!is_list(e)) return;
    SEXP node = dollar(e, "node");
    if (node != R_NilValue) {
      static const char* const syn[] = {"loop_test", "loop_next", "when_test", "loop_value",
                                        "loop_first", "loop_temp", "select_temp", "eof"};
      bool is_syn = false;
      for (const char* s : syn) {
        if (str_is(node, s)) is_syn = true;
      }
      if (!is_syn) {
        walk_expr(e, [&](SEXP x) {
          if (node_is(x, "array_ref") && !is_true(dollar(x, "sas_array"))) {
            has_array_ref = true;
          }
        });
      }
    }
    if (identical_str(node, "when_test")) {
      SEXP v = dollar(e, "values");
      if (is_list(v)) {
        for (R_xlen_t j = 0; j < Rf_xlength(v); ++j) note_arrays(VECTOR_ELT(v, j));
      }
    }
  }

  Ev instr_event(const Instr& i) {
    Ev ev;
    ev.op = i.op;
    ev.instr = &i;
    switch (i.op) {
      case OP_ASSIGN: {
        SEXP t = i.target;
        ev.uses = reads(i.expr);
        if (i.substr) {
          add_strings(nm, dollar(t, "name"), ev.uses);
          Vars a = reads(i.pos), b = reads(i.len);
          ev.uses.insert(ev.uses.end(), a.begin(), a.end());
          ev.uses.insert(ev.uses.end(), b.begin(), b.end());
        }
        if (node_is(t, "var")) {
          add_strings(nm, dollar(t, "name"), i.substr ? ev.may : ev.kills);
        } else if (node_is(t, "array_ref")) {
          SEXP ix = dollar(t, "index");
          if (is_list(ix)) {
            for (R_xlen_t j = 0; j < Rf_xlength(ix); ++j) {
              Vars a = reads(VECTOR_ELT(ix, j));
              ev.uses.insert(ev.uses.end(), a.begin(), a.end());
            }
          }
          ev.may = arr_vars(dollar(t, "name"));
          has_array_ref = true;
        }
        note_arrays(i.expr);
        break;
      }
      case OP_SUM: {
        add_strings(nm, dollar(i.target, "name"), ev.uses);
        Vars a = reads(i.expr);
        ev.uses.insert(ev.uses.end(), a.begin(), a.end());
        add_strings(nm, dollar(i.target, "name"), ev.kills);
        note_arrays(i.expr);
        break;
      }
      case OP_READ:
        ev.kills = reader_kills[i.reader - 1];
        break;
      case OP_INPUT: {
        ev.kills = reader_kills[i.reader - 1];
        if (is_list(i.items)) {
          for (R_xlen_t j = 0; j < Rf_xlength(i.items); ++j) {
            SEXP v = dollar(VECTOR_ELT(i.items, j), "v");
            if (v == R_NilValue) continue;
            Vars a = reads(v);
            ev.uses.insert(ev.uses.end(), a.begin(), a.end());
          }
        }
        break;
      }
      case OP_OUTPUT:
        for (int k : i.index) {
          if (k == NA_INTEGER) continue;
          for (int v : out_vars[k - 1]) add_unique(ev.uses, v);
        }
        break;
      case OP_PUT: {
        // stmt_exprs() of a PUT: the named items as variables, then the
        // pointer expressions
        SEXP items = dollar(i.stmt, "items");
        if (is_list(items)) {
          R_xlen_t n = Rf_xlength(items);
          for (R_xlen_t j = 0; j < n; ++j) {
            SEXP it = VECTOR_ELT(items, j);
            SEXP kd = dollar(it, "kind");
            if (str_is(kd, "value") || str_is(kd, "named")) {
              Vars a;
              add_strings(nm, dollar(it, "name"), a);
              for (int v : a) add_unique(ev.uses, v);
            }
          }
          for (R_xlen_t j = 0; j < n; ++j) {
            SEXP it = VECTOR_ELT(items, j);
            if (str_is(dollar(it, "kind"), "ptr") && dollar(it, "v") != R_NilValue) {
              for (int v : reads(dollar(it, "v"))) add_unique(ev.uses, v);
            }
          }
        }
        break;
      }
      case OP_HLOOKUP: {
        SEXP s = i.stmt;
        if (is_true(dollar(s, "explicit"))) {
          // the facts given with the statement (hl_stmt(), R/hash_lookup.R)
          add_strings(nm, dollar(s, "uses"), ev.uses);
          add_strings(nm, dollar(s, "kills"), ev.kills);
          add_strings(nm, dollar(s, "may"), ev.may);
          break;
        }
        bool miss = is_true(dollar(s, "missing"));
        add_strings(nm, dollar(s, "keys"), ev.uses);
        if (!miss) add_strings(nm, dollar(s, "data"), ev.uses);
        add_strings(nm, dollar(s, "rc"), ev.kills);
        if (miss) add_strings(nm, dollar(s, "data"), ev.kills);
        if (!miss) add_strings(nm, dollar(s, "data"), ev.may);
        break;
      }
      case OP_CALL: {
        if (is_list(i.args)) {
          for (R_xlen_t j = 0; j < Rf_xlength(i.args); ++j) {
            for (int v : reads(VECTOR_ELT(i.args, j))) add_unique(ev.uses, v);
          }
        }
        if (is_list(i.targets)) {
          for (R_xlen_t j = 0; j < Rf_xlength(i.targets); ++j) {
            SEXP t = VECTOR_ELT(i.targets, j);
            if (node_is(t, "var")) add_strings(nm, dollar(t, "name"), ev.may);
          }
        }
        break;
      }
    }
    ev.uses = unique_of(ev.uses);
    return ev;
  }

  // blocks reachable from position p (itself only on a cycle)
  const std::vector<char>& reach(int p) {
    if (reach_done[p]) return reach_memo[p];
    std::vector<char> seen(ids.size(), 0);
    std::vector<int> todo(succ[p].begin(), succ[p].end());
    while (!todo.empty()) {
      int b = todo.back();
      todo.pop_back();
      if (seen[b]) continue;
      seen[b] = 1;
      for (int q : succ[b]) {
        if (!seen[q]) todo.push_back(q);
      }
    }
    reach_memo[p] = std::move(seen);
    reach_done[p] = 1;
    return reach_memo[p];
  }

  // dominator sets as the greatest fixpoint (dsir_dom_fixpoint()): bit sets
  std::vector<std::vector<uint64_t>> dom_fixpoint(
      const std::vector<std::vector<int>>& edges, const std::vector<char>& fixed, bool none_all,
      const std::vector<int>& order
  ) {
    int n = static_cast<int>(ids.size());
    std::vector<uint64_t> all(wds, ~uint64_t(0));
    if (n % 64) all[wds - 1] = (uint64_t(1) << (n % 64)) - 1;
    auto self = [&](int b) {
      std::vector<uint64_t> x(wds, 0);
      x[b / 64] |= uint64_t(1) << (b % 64);
      return x;
    };
    std::vector<std::vector<uint64_t>> d(n, all);
    for (int b = 0; b < n; ++b) {
      if (fixed[b]) d[b] = self(b);
    }
    std::vector<int> ord;
    for (int b : order) {
      if (!fixed[b]) ord.push_back(b);
    }
    std::vector<uint64_t> s(wds);
    for (;;) {
      bool changed = false;
      for (int b : ord) {
        const std::vector<int>& p = edges[b];
        if (p.empty()) {
          s = none_all ? all : self(b);
        } else {
          s = d[p[0]];
          for (size_t q = 1; q < p.size(); ++q) {
            const std::vector<uint64_t>& o = d[p[q]];
            for (int w = 0; w < wds; ++w) s[w] &= o[w];
          }
          s[b / 64] |= uint64_t(1) << (b % 64);
        }
        if (s != d[b]) {
          d[b] = s;
          changed = true;
        }
      }
      if (!changed) break;
    }
    return d;
  }
  static bool bit(const std::vector<uint64_t>& x, int b) { return (x[b / 64] >> (b % 64)) & 1u; }

  std::string key_of(int p, int k) const {
    return "B" + std::to_string(ids[p] + 1) + ":" + std::to_string(k + 1);
  }
};

struct Key {
  int p, k;  // position, event (0-based)
  bool operator==(const Key& o) const { return p == o.p && k == o.k; }
};

}  // namespace

[[cpp11::register]]
SEXP dsir_cfg_cpp(SEXP stmts, SEXP ctx, bool want_ir) {
  Lower L;
  L.out_names = elt2(ctx, "out_names");
  int entry_b = L.new_block(0);
  L.cur = entry_b;
  Ctx c0;
  bool ok = L.lower_list(stmts, c0);
  if (!ok) {
    cpp11::sexp m = mk_str(L.error);
    LB r;
    r.add("error", m);
    return r.make();
  }
  L.term(T_END, R_NilValue);
  int nb = static_cast<int>(L.blocks.size());

  // reachable blocks (breadth first from the entry)
  std::vector<char> seen(nb, 0);
  std::vector<int> order_seen;
  {
    std::vector<int> todo{entry_b};
    size_t h = 0;
    while (h < todo.size()) {
      int id = todo[h++];
      if (seen[id]) continue;
      seen[id] = 1;
      order_seen.push_back(id);
      for (int q : succ_of(L.blocks[id].term)) todo.push_back(q);
    }
  }

  // LAG/DIF sites: every list in the fields of an instruction (stmt excluded)
  // and in branch conditions, first site per id in block order
  bool no_lags = is_true(elt2(ctx, "no_lags"));
  std::vector<int> lag_id, lag_n, lag_block;
  std::vector<SEXP> lag_fn;
  if (!no_lags) {
    std::vector<int> found_ids;
    auto walk = [&](SEXP x, int b) {
      std::vector<SEXP> st;
      if (is_list(x)) st.push_back(x);
      while (!st.empty()) {
        SEXP y = st.back();
        st.pop_back();
        SEXP site = dollar(y, "site");
        SEXP lag = dollar(y, "lag");
        if (site != R_NilValue && lag != R_NilValue) {
          int id = int_line(site);
          if (std::find(found_ids.begin(), found_ids.end(), id) == found_ids.end()) {
            found_ids.push_back(id);
            lag_id.push_back(id);
            lag_fn.push_back(dollar(lag, "kind"));
            lag_n.push_back(int_line(dollar(lag, "n")));
            lag_block.push_back(b);
          }
        }
        for (R_xlen_t j = Rf_xlength(y) - 1; j >= 0; --j) {
          SEXP z = VECTOR_ELT(y, j);
          if (is_list(z)) st.push_back(z);
        }
      }
    };
    for (int b = 0; b < nb; ++b) {
      for (const Instr& i : L.blocks[b].instrs) {
        for (SEXP f : {i.target, i.expr, i.pos, i.len, i.items, i.targets, i.args}) walk(f, b);
      }
      if (L.blocks[b].term.term == T_BRANCH) walk(L.blocks[b].term.cond, b);
    }
  }
  std::vector<int> lag_ord(lag_id.size());
  for (size_t j = 0; j < lag_ord.size(); ++j) lag_ord[j] = static_cast<int>(j);
  std::stable_sort(lag_ord.begin(), lag_ord.end(), [&](int a, int b) {
    return lag_id[a] < lag_id[b];
  });

  // ---- facts ----
  Facts F;
  F.L = &L;
  F.ctx = ctx;
  for (int b = 0; b < nb; ++b) {
    if (seen[b]) F.ids.push_back(b);
  }
  int n = static_cast<int>(F.ids.size());
  F.pos_of.assign(nb, -1);
  for (int p = 0; p < n; ++p) F.pos_of[F.ids[p]] = p;
  F.entry = F.pos_of[entry_b];
  F.wds = (n + 63) / 64;
  {
    SEXP ov = elt2(ctx, "out_vars");
    for (R_xlen_t j = 0; j < Rf_xlength(ov); ++j) {
      Vars v;
      add_strings(F.nm, VECTOR_ELT(ov, j), v);
      F.out_vars.push_back(v);
    }
    SEXP rk = elt2(ctx, "reader_kills");
    for (R_xlen_t j = 0; j < Rf_xlength(rk); ++j) {
      Vars v;
      add_strings(F.nm, VECTOR_ELT(rk, j), v);
      F.reader_kills.push_back(v);
    }
    SEXP an = elt2(ctx, "arr_names");
    SEXP at = elt2(ctx, "arr_temp");
    SEXP ae = elt2(ctx, "arr_elems");
    for (R_xlen_t j = 0; j < Rf_xlength(an); ++j) {
      std::string k = CHAR(STRING_ELT(an, j));
      if (!F.arr_index.count(k)) F.arr_index.emplace(k, static_cast<int>(j));
      F.arr_temp.push_back(LOGICAL(at)[j] == TRUE);
      Vars v;
      add_strings(F.nm, VECTOR_ELT(ae, j), v);
      F.arr_elems.push_back(v);
    }
  }
  if (static_cast<int>(F.reader_kills.size()) < L.reader) {
    cpp11::sexp m = mk_str("dsir_cfg(): a read without its source slot");
    LB r;
    r.add("error", m);
    return r.make();
  }

  for (int p = 0; p < n; ++p) {
    for (const Instr& i : F.blk(p).instrs) {
      if (i.op == OP_OUTPUT) F.explicit_output = true;
    }
  }
  Vars implicit_uses;
  if (!F.explicit_output) {
    for (const Vars& v : F.out_vars) {
      for (int x : v) add_unique(implicit_uses, x);
    }
  }
  F.events.resize(n);
  F.succ.resize(n);
  for (int p = 0; p < n; ++p) {
    Block& b = F.blk(p);
    for (const Instr& i : b.instrs) F.events[p].push_back(F.instr_event(i));
    const TermR& t = b.term;
    if (t.term == T_BRANCH) {
      F.note_arrays(t.cond);
      Ev e;
      e.uses = F.reads(t.cond);
      e.op = EV_BRANCH;
      F.events[p].push_back(e);
    } else if (t.term == T_END || t.term == T_RETURN) {
      Ev e;
      e.uses = implicit_uses;
      e.op = EV_END;
      F.events[p].push_back(e);
    }
    for (int q : succ_of(t)) F.succ[p].push_back(F.pos_of[q]);
  }

  // predecessors (sorted), reverse postorder
  std::vector<std::vector<int>> preds(n);
  for (int p = 0; p < n; ++p) {
    for (int q : F.succ[p]) preds[q].push_back(p);
  }
  for (auto& v : preds) {
    std::sort(v.begin(), v.end());
    v.erase(std::unique(v.begin(), v.end()), v.end());
  }
  std::vector<int> rpo;
  {
    std::vector<char> sn(n, 0);
    std::vector<int> post, stack, posn;
    if (n > 0) {
      stack.push_back(F.entry);
      posn.push_back(0);
      sn[F.entry] = 1;
      while (!stack.empty()) {
        int v = stack.back();
        size_t k = posn.back();
        const std::vector<int>& ch = F.succ[v];
        while (k < ch.size() && sn[ch[k]]) ++k;
        if (k < ch.size()) {
          posn.back() = static_cast<int>(k) + 1;
          int w = ch[k];
          sn[w] = 1;
          stack.push_back(w);
          posn.push_back(0);
        } else {
          post.push_back(v);
          stack.pop_back();
          posn.pop_back();
        }
      }
    }
    rpo.assign(post.rbegin(), post.rend());
    for (int p = 0; p < n; ++p) {
      if (!sn[p]) rpo.push_back(p);
    }
  }
  std::vector<char> fixed_dom(n, 0);
  if (n > 0) fixed_dom[F.entry] = 1;
  F.dom = F.dom_fixpoint(preds, fixed_dom, false, rpo);
  std::vector<char> is_end(n, 0);
  std::vector<std::vector<int>> rsucc(n);
  for (int p = 0; p < n; ++p) {
    const TermR& t = F.blk(p).term;
    is_end[p] = t.term == T_END || t.term == T_RETURN;
    if (t.term == T_BRANCH && t.eof) {
      rsucc[p].push_back(F.pos_of[t.f]);
    } else {
      rsucc[p] = F.succ[p];
    }
  }
  std::vector<int> rrpo(rpo.rbegin(), rpo.rend());
  {
    auto pd = F.dom_fixpoint(rsucc, is_end, true, rrpo);
    F.pdom_entry = n > 0 ? pd[F.entry] : std::vector<uint64_t>();
  }

  // variables read before they are set, carried from the previous row
  auto exposed_of = [&](int v) {
    std::vector<Key> hit;
    std::vector<char> sn(n, 0);
    std::vector<int> todo{F.entry};
    size_t h = 0;
    while (h < todo.size()) {
      int b = todo[h++];
      if (sn[b]) continue;
      sn[b] = 1;
      bool killed = false;
      const std::vector<Ev>& evs = F.events[b];
      for (size_t k = 0; k < evs.size(); ++k) {
        if (has(evs[k].uses, v)) hit.push_back({b, static_cast<int>(k)});
        if (has(evs[k].kills, v)) {
          killed = true;
          break;
        }
      }
      if (!killed) {
        for (int q : F.succ[b]) todo.push_back(q);
      }
    }
    return hit;
  };
  Vars set_somewhere;
  {
    std::vector<char> mark;
    for (int p = 0; p < n; ++p) {
      for (const Ev& e : F.events[p]) {
        for (const Vars* vs : {&e.kills, &e.may}) {
          for (int v : *vs) {
            if (v >= static_cast<int>(mark.size())) mark.resize(v + 1, 0);
            if (!mark[v]) {
              mark[v] = 1;
              set_somewhere.push_back(v);
            }
          }
        }
      }
    }
  }
  Vars cand;
  {
    Vars u;
    add_strings(F.nm, elt2(ctx, "not_reset"), u);
    u = unique_of(u);
    for (int v : set_somewhere) {
      if (F.nm.s[v].compare(0, 4, ".ta_") == 0) add_unique(u, v);
    }
    std::vector<char> in_set(F.nm.s.size(), 0);
    for (int v : set_somewhere) in_set[v] = 1;
    for (int v : u) {
      if (v < static_cast<int>(in_set.size()) && in_set[v]) cand.push_back(v);
    }
  }
  Vars state;
  std::vector<std::vector<Key>> exposed;  // parallel to state
  for (int v : cand) {
    std::vector<Key> h = exposed_of(v);
    if (!h.empty()) {
      state.push_back(v);
      exposed.push_back(h);
    }
  }
  // sites
  struct Site {
    int p, k, op, var;
    bool once;
  };
  std::vector<Site> sites;
  for (int p = 0; p < n; ++p) {
    const std::vector<Instr>& in = F.blk(p).instrs;
    for (size_t k = 0; k < in.size(); ++k) {
      int var = -1;
      if (in[k].op == OP_SUM) {
        Vars a;
        add_strings(F.nm, dollar(in[k].target, "name"), a);
        if (!a.empty()) var = a[0];
      }
      sites.push_back({p, static_cast<int>(k), in[k].op, var, F.once(p)});
    }
  }
  // live LAG/DIF sites (ordered by id)
  for (int j : lag_ord) {
    int p = F.pos_of[lag_block[j]];
    if (p >= 0) F.lags.push_back({lag_id[j], p});
  }
  std::vector<int> rd;
  for (size_t j = 0; j < sites.size(); ++j) {
    if (sites[j].op == OP_READ || sites[j].op == OP_INPUT) rd.push_back(static_cast<int>(j));
  }
  int read_dom = NA_LOGICAL;
  if (rd.size() > 1) {
    read_dom = FALSE;
  } else if (rd.size() == 1) {
    const Site& r = sites[rd[0]];
    bool all_free = true;
    for (int p = 0; p < n && all_free; ++p) {
      if (p == r.p) continue;
      const Block& b = F.blk(p);
      bool fr = Facts::bit(F.dom[p], r.p) || (b.instrs.empty() && b.term.term == T_JUMP);
      if (!fr) all_free = false;
    }
    read_dom = (r.k == 0 && all_free && r.once) ? TRUE : FALSE;
  }
  std::vector<int> cond_lag;
  for (auto& lg : F.lags) {
    if (!F.once(lg.second)) cond_lag.push_back(lg.first);
  }
  Vars cond_sum;
  std::vector<int> cond_out;
  for (const Site& s : sites) {
    if (s.op == OP_SUM && !s.once && s.var >= 0) add_unique(cond_sum, s.var);
    if (s.op == OP_OUTPUT && !s.once &&
        std::find(cond_out.begin(), cond_out.end(), s.p) == cond_out.end()) {
      cond_out.push_back(s.p);
    }
  }
  int cond_read = NA_LOGICAL;
  if (rd.size() == 1) {
    cond_read = sites[rd[0]].once ? FALSE : TRUE;
  } else if (rd.size() > 1) {
    cond_read = TRUE;
  }

  // ---- the graph part of the level (dsir_level()) ----
  F.reach_memo.resize(n);
  F.reach_done.assign(n, 0);
  std::vector<std::string> l3, l2, na;
  auto term_of = [&](int p) { return F.blk(p).term.term; };
  if (F.has_array_ref) l3.push_back("array references");
  if (is_true(elt2(ctx, "array_stmt"))) l3.push_back("ARRAY statement");
  if (!L.loops.empty()) l3.push_back("DO loop");
  bool any_abort = false, any_call = false, any_stop = false, any_return = false;
  for (int p = 0; p < n; ++p) {
    int t = term_of(p);
    if (t == T_ABORT) any_abort = true;
    if (t == T_STOP && !F.blk(p).term.eof) any_stop = true;
    if (t == T_RETURN) any_return = true;
  }
  for (int p = 0; p < n && !any_call; ++p) {
    for (const Instr& in : F.blk(p).instrs) {
      if (in.op != OP_CALL) continue;
      // CALL MISSING / SORTN / SORTC are vectorised by the L1/L2 generators
      // (sas_call_missing(), sas_call_sortn(), sas_call_sortc()); other
      // routines stay row by row
      if (
        str_is(in.routine, "missing") || str_is(in.routine, "sortn") ||
        str_is(in.routine, "sortc")
      ) {
        continue;
      }
      any_call = true;
      break;
    }
  }
  if (any_abort) l3.push_back("SELECT without OTHERWISE (runtime error semantics)");
  if (any_call) l3.push_back("CALL routine");
  if (any_stop) l3.push_back("STOP statement");
  if (any_return) l3.push_back("RETURN statement");

  auto all_put = [&](const std::vector<Instr>& in, size_t from) {
    for (size_t j = from; j < in.size(); ++j) {
      if (in[j].op != OP_PUT) return false;
    }
    return true;
  };
  auto tail_only = [&](int p, int k) {
    const Block& b = F.blk(p);
    if (!all_put(b.instrs, static_cast<size_t>(k) + 1)) return false;
    std::vector<int> rs{p};
    const std::vector<char>& r = F.reach(p);
    for (int q = 0; q < n; ++q) {
      if (r[q]) rs.push_back(q);
    }
    // (the order of the blocks does not change the answer)
    for (int q : rs) {
      const Block& bb = F.blk(q);
      if (q != p && !all_put(bb.instrs, 0)) return false;
      int t = bb.term.term;
      if (t != T_JUMP && t != T_END && t != T_RETURN) return false;
    }
    return true;
  };
  for (const Site& s : sites) {
    if (s.op != OP_PUT) continue;
    if (!tail_only(s.p, s.k)) {
      l3.push_back("PUT followed by other executable statements");
      break;
    }
  }
  int n_readers = Rf_asInteger(elt2(ctx, "n_readers"));
  if (read_dom == FALSE && n_readers == 1) {
    l3.push_back("the read does not dominate the step (conditional, repeated or late read)");
  }

  auto last_uses = [&](int p) -> const Vars& {
    static const Vars none;
    const std::vector<Ev>& evs = F.events[p];
    return evs.empty() ? none : evs.back().uses;
  };
  auto any_in = [&](const Vars& a, const Vars& b) {
    for (int x : a) {
      if (has(b, x)) return true;
    }
    return false;
  };
  // LAG/DIF
  if (!cond_lag.empty()) {
    std::vector<char> bad(n, 0);
    bool any_bad = false;
    for (int p = 0; p < n; ++p) {
      const TermR& t = F.blk(p).term;
      if (t.term != T_BRANCH || t.eof) continue;
      bad[p] = has_lag_call(t.cond) || any_in(last_uses(p), state);
      if (bad[p]) any_bad = true;
    }
    std::vector<char> tainted = bad;
    if (any_bad) {
      std::vector<char> sn(n, 0);
      std::vector<int> todo;
      for (int p = 0; p < n; ++p) {
        if (bad[p]) todo.insert(todo.end(), F.succ[p].begin(), F.succ[p].end());
      }
      while (!todo.empty()) {
        int b = todo.back();
        todo.pop_back();
        if (sn[b]) continue;
        sn[b] = 1;
        for (int q : F.succ[b]) {
          if (!sn[q]) todo.push_back(q);
        }
      }
      for (int p = 0; p < n; ++p) tainted[p] = bad[p] || sn[p];
    }
    bool cond_ok = true;
    for (int id : cond_lag) {
      int lb = -1;
      for (auto& lg : F.lags) {
        if (lg.first == id) {
          lb = lg.second;
          break;
        }
      }
      if (lb < 0 || F.blk(lb).loop != 0 || tainted[lb]) cond_ok = false;
    }
    if (cond_ok) {
      l2.push_back("LAG/DIF under conditions on the current row");
    } else {
      l3.push_back("conditional LAG/DIF (queue updated only when executed)");
    }
  } else if (!F.lags.empty()) {
    l2.push_back("unconditional LAG/DIF");
  }

  // a branch whose true successor is position `p`: on FIRST. (`first`) or
  // on any condition; the first such block in block order, -1 without one
  auto flag_branch = [&](int p, bool first) {
    for (int q = 0; q < n; ++q) {
      const TermR& t = F.blk(q).term;
      if (t.term == T_BRANCH && F.pos_of[t.t] == p && !t.eof) {
        if (!first) return q;
        if (node_is(t.cond, "var")) {
          SEXP nmv = dollar(t.cond, "name");
          if (TYPEOF(nmv) == STRSXP) {
            for (R_xlen_t j = 0; j < Rf_xlength(nmv); ++j) {
              if (STRING_ELT(nmv, j) != NA_STRING &&
                  std::strncmp(CHAR(STRING_ELT(nmv, j)), "first.", 6) == 0) {
                return q;
              }
            }
          }
        }
      }
    }
    return -1;
  };
  int n_outputs = static_cast<int>(Rf_xlength(L.out_names));

  // explicit OUTPUT
  {
    std::vector<int> outs;
    for (size_t j = 0; j < sites.size(); ++j) {
      if (sites[j].op == OP_OUTPUT) outs.push_back(static_cast<int>(j));
    }
    if (!outs.empty()) {
      bool ok = false;
      if (outs.size() == 1 && n_outputs <= 1) {
        const Site& o = sites[outs[0]];
        const Block& b = F.blk(o.p);
        const Instr& ins = b.instrs[o.k];
        if (Rf_xlength(ins.targets) == 0 && b.loop == 0 && tail_only(o.p, o.k)) {
          if (o.once) {
            ok = true;
          } else {
            int fb = flag_branch(o.p, false);
            ok = fb >= 0 && F.in_pdom_entry(fb) && b.instrs.size() == 1;
          }
        }
      }
      bool each = n_outputs <= 1;
      if (each) {
        for (int j : outs) {
          const Block& b = F.blk(sites[j].p);
          if (!(Rf_xlength(b.instrs[sites[j].k].targets) == 0 && b.loop == 0)) each = false;
        }
      }
      if (ok) {
        l2.push_back("OUTPUT at the end of the step");
      } else if (each) {
        l2.push_back("OUTPUT statements (each writes the output columns where it stands)");
      } else {
        l3.push_back("explicit OUTPUT");
      }
    }
  }

  // the variables carried across rows
  {
    bool not_carried = false;
    for (const Site& s : sites) {
      if (s.op == OP_SUM && s.var >= 0 && !has(state, s.var)) not_carried = true;
    }
    if (not_carried) l3.push_back("sum statement on a variable not carried across rows");
  }
  Vars recur_names, retain_vars, by_vars, sum_resets;
  add_strings(F.nm, elt2(ctx, "recur_names"), recur_names);
  // sum statements whose reset under conditions classify_step() planned
  add_strings(F.nm, elt2(ctx, "sum_resets"), sum_resets);
  add_strings(F.nm, elt2(ctx, "retain_vars"), retain_vars);
  add_strings(F.nm, elt2(ctx, "by_vars"), by_vars);
  bool has_by = is_true(elt2(ctx, "has_by"));
  auto ev_at = [&](const Key& k) -> const Ev& { return F.events[k.p][k.k]; };
  auto contains_key = [](const std::vector<Key>& v, const Key& k) {
    return std::find(v.begin(), v.end(), k) != v.end();
  };
  for (size_t si = 0; si < state.size(); ++si) {
    int v = state[si];
    const std::string& vn = F.nm.s[v];
    const std::vector<Key>& exv = exposed[si];
    std::vector<Key> defs, sum_defs;
    for (int p = 0; p < n; ++p) {
      for (size_t k = 0; k < F.events[p].size(); ++k) {
        const Ev& e = F.events[p][k];
        if (has(e.kills, v) || has(e.may, v)) {
          defs.push_back({p, static_cast<int>(k)});
          if (e.op == OP_SUM) sum_defs.push_back({p, static_cast<int>(k)});
        }
      }
    }
    if (vn.compare(0, 4, ".ta_") == 0) {
      l3.push_back("temporary array state");
    } else if (has(sum_resets, v)) {
      l2.push_back("sum statement with a reset under conditions on the current row");
    } else if (!sum_defs.empty()) {
      if (sum_defs.size() > 1) {
        l3.push_back("several sum statements on one variable");
        continue;
      }
      const Key sd = sum_defs[0];
      int sb = sd.p;
      bool exposed_ok = exv.size() == 1 && exv[0] == sd;
      if (has(cond_sum, v)) {
        bool cond_ok = F.blk(sb).loop == 0;
        if (cond_ok) {
          Vars sv = state;
          sv.push_back(v);
          for (int p = 0; p < n; ++p) {
            const TermR& t = F.blk(p).term;
            if (t.term != T_BRANCH) continue;
            if (!(p == sb || F.reach(p)[sb])) continue;
            bool lag_blk = false;
            for (auto& lg : F.lags) {
              if (lg.second == p) lag_blk = true;
            }
            if (!t.eof && (lag_blk || any_in(last_uses(p), sv))) {
              cond_ok = false;
              break;
            }
          }
        }
        const std::vector<char>& after = F.reach(sb);
        exposed_ok = contains_key(exv, sd);
        if (exposed_ok) {
          for (const Key& k : exv) {
            if (k == sd) continue;
            if (!after[k.p]) exposed_ok = false;
          }
        }
        if (!cond_ok) {
          l3.push_back("conditional or nested sum statement");
          continue;
        }
      }
      std::string outside = "sum variable " + vn + " is used outside the accumulate pattern";
      if (!exposed_ok) {
        l3.push_back(outside);
        continue;
      }
      std::vector<Key> resets;
      for (const Key& k : defs) {
        if (!contains_key(sum_defs, k) && !contains_key(resets, k)) resets.push_back(k);
      }
      if (resets.size() > 1) {
        l3.push_back(outside);
        continue;
      }
      if (resets.size() == 1) {
        const Ev& r = ev_at(resets[0]);
        int rb = resets[0].p;
        int fb = flag_branch(rb, true);
        SEXP rx = r.op == OP_ASSIGN ? r.instr->expr : R_NilValue;
        bool shape = r.op == OP_ASSIGN && r.kills.size() == 1 &&
                     (node_is(rx, "num") || node_is(rx, "missing")) &&
                     F.blk(rb).instrs.size() == 1 && fb >= 0 && F.blk(rb).loop == 0 &&
                     F.reach(rb)[sb];
        if (!shape) {
          l3.push_back(outside);
          continue;
        }
        bool tied = false;
        if (has_by) {
          SEXP fv = dollar(F.blk(fb).term.cond, "name");
          std::string s = str1(fv);
          size_t at = s.find("first.");
          if (at != std::string::npos) s.erase(at, 6);
          auto it = F.nm.id.find(s);
          tied = it != F.nm.id.end() && has(by_vars, it->second);
        }
        if (!tied) {
          l3.push_back("sum reset not tied to a BY variable");
          continue;
        }
        bool is_na;
        if (node_is(rx, "num")) {
          SEXP val = dollar(rx, "value");
          is_na = Rf_xlength(val) == 1 &&
                  ((TYPEOF(val) == REALSXP && ISNAN(REAL(val)[0])) ||
                   ((TYPEOF(val) == INTSXP || TYPEOF(val) == LGLSXP) &&
                    INTEGER(val)[0] == NA_INTEGER));
        } else {
          is_na = true;  // a missing value constant
        }
        if (is_na && !identical_str(dollar(rx, "code"), ".")) {
          l3.push_back("sum reset to a special missing value");
          continue;
        }
      }
      l2.push_back("sum statement (RETAIN + accumulate)");
    } else if (has(recur_names, v)) {
      l2.push_back("retained running value (v = v + e)");
    } else if (has(retain_vars, v)) {
      auto def_after = [&](const Key& key) {
        const std::vector<char>& r = F.reach(key.p);
        for (const Key& d : defs) {
          if ((d.p == key.p && d.k > key.k) || r[d.p]) return true;
        }
        return false;
      };
      bool uses_ok = true;
      for (const Key& k : exv) {
        if (def_after(k)) uses_ok = false;
      }
      Vars sv = state;
      sv.push_back(v);
      bool any_no = false, any_nested = false;
      for (const Key& k : defs) {
        const Ev& e = ev_at(k);
        int b = k.p;
        if (e.op != OP_ASSIGN || !(e.kills.size() == 1 && e.kills[0] == v) ||
            F.blk(b).loop != 0) {
          any_no = true;
          continue;
        }
        std::vector<SEXP> conds{e.instr->expr};
        if (!F.in_pdom_entry(b)) {
          std::vector<int> ps;
          for (int q = 0; q < n; ++q) {
            const TermR& t = F.blk(q).term;
            if (t.term == T_BRANCH && F.pos_of[t.t] == b) ps.push_back(q);
          }
          if (ps.size() != 1 || !F.in_pdom_entry(ps[0])) {
            any_nested = true;
            continue;
          }
          const TermR& pt = F.blk(ps[0]).term;
          const TermR& bt = F.blk(b).term;
          if (F.blk(b).instrs.size() != 1 || bt.term != T_JUMP || pt.f != bt.to) {
            any_no = true;
            continue;
          }
          conds.push_back(pt.cond);
        }
        bool bad = false;
        for (SEXP x : conds) {
          if (has_lag_call(x) || any_in(F.expr_reads(x), sv)) bad = true;
        }
        if (bad) any_no = true;
      }
      std::vector<int> dels;
      for (int p = 0; p < n; ++p) {
        if (term_of(p) == T_DELETE) dels.push_back(p);
      }
      bool del_between = false;
      if (defs.size() > 1 && !dels.empty()) {
        for (const Key& k : defs) {
          const std::vector<char> r = F.reach(k.p);
          std::vector<int> d_k;
          for (int d : dels) {
            if (r[d]) d_k.push_back(d);
          }
          if (d_k.empty()) continue;
          std::vector<int> later;
          for (const Key& o : defs) {
            if (o == k) continue;
            if (o.p != k.p && std::find(later.begin(), later.end(), o.p) == later.end()) {
              later.push_back(o.p);
            }
          }
          for (int b2 : later) {
            if (!r[b2]) continue;
            const std::vector<char>& r2 = F.reach(b2);
            for (int d : d_k) {
              if (!r2[d]) del_between = true;
            }
          }
          if (del_between) break;
        }
      }
      if (!uses_ok || any_no || del_between) {
        l3.push_back("RETAIN of assigned variable " + vn);
      } else if (any_nested) {
        na.push_back("carried variable " + vn + " assigned under nested conditions");
      } else {
        l2.push_back("retained value carried forward (baseline / LOCF)");
      }
    } else {
      l3.push_back("cross-row variable " + vn + " not covered by a pattern");
    }
  }

  // ---- results ----
  // reasons naming a variable keep its encoding
  auto chr_vec = [&](const std::vector<std::string>& x) {
    SEXP out = PROTECT(Rf_allocVector(STRSXP, x.size()));
    for (size_t j = 0; j < x.size(); ++j) {
      cetype_t enc = CE_NATIVE;
      for (size_t v = 0; v < F.nm.s.size(); ++v) {
        if (F.nm.enc[v] == CE_UTF8 && x[j].find(F.nm.s[v]) != std::string::npos) {
          enc = CE_UTF8;
          break;
        }
      }
      SET_STRING_ELT(out, j, Rf_mkCharCE(x[j].c_str(), enc));
    }
    UNPROTECT(1);
    return out;
  };
  auto var_vec = [&](const Vars& x) {
    SEXP out = PROTECT(Rf_allocVector(STRSXP, x.size()));
    for (size_t j = 0; j < x.size(); ++j) SET_STRING_ELT(out, j, F.nm.chr(x[j]));
    UNPROTECT(1);
    return out;
  };
  auto block_name = [&](int b) { return "B" + std::to_string(b + 1); };

  LB out;
  cpp11::sexp s_l3 = chr_vec(l3), s_l2 = chr_vec(l2), s_na = chr_vec(na);
  out.add("l3", s_l3);
  out.add("l2", s_l2);
  out.add("na", s_na);

  // the summary facts
  cpp11::sexp f_crl = var_vec(state);
  cpp11::sexp f_exp = Rf_allocVector(VECSXP, state.size());
  {
    SEXP nmv = PROTECT(Rf_allocVector(STRSXP, state.size()));
    for (size_t j = 0; j < state.size(); ++j) {
      SEXP k = PROTECT(Rf_allocVector(STRSXP, exposed[j].size()));
      for (size_t q = 0; q < exposed[j].size(); ++q) {
        SET_STRING_ELT(k, q, Rf_mkChar(F.key_of(exposed[j][q].p, exposed[j][q].k).c_str()));
      }
      SET_VECTOR_ELT(f_exp, j, k);
      SET_STRING_ELT(nmv, j, F.nm.chr(state[j]));
      UNPROTECT(1);
    }
    Rf_setAttrib(f_exp, R_NamesSymbol, nmv);
    UNPROTECT(1);
  }
  cpp11::sexp f_lag = Rf_allocVector(INTSXP, cond_lag.size());
  for (size_t j = 0; j < cond_lag.size(); ++j) INTEGER(f_lag)[j] = cond_lag[j];
  cpp11::sexp f_sum = var_vec(cond_sum);
  cpp11::sexp f_out = Rf_allocVector(STRSXP, cond_out.size());
  for (size_t j = 0; j < cond_out.size(); ++j) {
    SET_STRING_ELT(f_out, j, Rf_mkChar(block_name(F.ids[cond_out[j]]).c_str()));
  }
  LB cond;
  cond.add("lag", f_lag);
  cond.add("sum", f_sum);
  cond.add("output", f_out);
  cpp11::sexp f_read = Rf_ScalarLogical(cond_read);
  cond.add("read", f_read);
  cpp11::sexp f_cond = cond.make();
  std::vector<int> ends;
  for (int p = 0; p < n; ++p) {
    if (is_end[p]) ends.push_back(F.ids[p]);
  }
  cpp11::sexp f_ends = Rf_allocVector(STRSXP, ends.size());
  for (size_t j = 0; j < ends.size(); ++j) {
    SET_STRING_ELT(f_ends, j, Rf_mkChar(block_name(ends[j]).c_str()));
  }
  cpp11::sexp f_eo = Rf_ScalarLogical(F.explicit_output);
  cpp11::sexp f_rd = Rf_ScalarLogical(read_dom);
  cpp11::sexp f_nsm = Rf_ScalarLogical(FALSE);
  cpp11::sexp f_ar = Rf_ScalarLogical(F.has_array_ref);
  LB facts;
  facts.add("explicit_output", f_eo);
  facts.add("cross_row_live", f_crl);
  facts.add("exposed", f_exp);
  facts.add("read_dominates", f_rd);
  facts.add("conditional", f_cond);
  facts.add("needs_state_machine", f_nsm);
  facts.add("iteration_ends", f_ends);
  facts.add("array_refs", f_ar);
  cpp11::sexp s_facts = facts.make();
  out.add("facts", s_facts);

  if (want_ir) {
    // the blocks, loops, LAG/DIF sites and unreachable lines as R lists
    auto bname = [&](int b) -> SEXP { return mk_str(block_name(b)); };
    std::vector<cpp11::sexp> hold;
    auto H = [&](SEXP x) {
      hold.emplace_back(x);
      return x;
    };
    auto instr_list = [&](const Instr& i) {
      LB b;
      b.add("op", H(mk_str(OP_NAMES[i.op])));
      b.add("line", i.line);
      b.add("col", i.col);
      switch (i.op) {
        case OP_ASSIGN:
          b.add("target", i.target);
          b.add("expr", i.expr);
          if (i.substr) {
            b.add("substr", H(Rf_ScalarLogical(TRUE)));
            b.add("pos", i.pos);
            b.add("len", i.len);
          }
          break;
        case OP_SUM:
          b.add("target", i.target);
          b.add("expr", i.expr);
          break;
        case OP_READ:
          b.add("reader", H(mk_int(i.reader)));
          b.add("kind", i.kind);
          break;
        case OP_INPUT:
          b.add("reader", H(mk_int(i.reader)));
          b.add("items", i.items);
          break;
        case OP_OUTPUT: {
          b.add("targets", i.targets);
          SEXP ix = H(Rf_allocVector(INTSXP, i.index.size()));
          for (size_t j = 0; j < i.index.size(); ++j) INTEGER(ix)[j] = i.index[j];
          b.add("index", ix);
          break;
        }
        case OP_PUT:
          b.add("items", i.items);
          break;
        case OP_CALL:
          b.add("routine", i.routine);
          b.add("args", i.args);
          b.add("targets", i.targets);
          break;
      }
      b.add("stmt", i.stmt);
      return H(b.make());
    };
    auto term_list = [&](const TermR& t) -> SEXP {
      if (t.term == T_NONE) return R_NilValue;
      LB b;
      b.add("term", H(mk_str(TERM_NAMES[t.term])));
      b.add("line", t.line);
      switch (t.term) {
        case T_JUMP:
          b.add("to", H(bname(t.to)));
          break;
        case T_BRANCH:
          b.add("cond", t.cond);
          b.add("true", H(bname(t.t)));
          b.add("false", H(bname(t.f)));
          if (t.eof) b.add("eof", H(Rf_ScalarLogical(TRUE)));
          break;
        case T_STOP:
          if (t.eof) b.add("eof", H(Rf_ScalarLogical(TRUE)));
          break;
        case T_ABORT:
          b.add("kind", H(mk_str("select")));
          b.add("msg", H(mk_str("no WHEN clause matched and there is no OTHERWISE clause")));
          break;
      }
      return H(b.make());
    };
    SEXP blocks = H(Rf_allocVector(VECSXP, n));
    SEXP bnames = H(Rf_allocVector(STRSXP, n));
    for (int p = 0; p < n; ++p) {
      const Block& b = F.blk(p);
      SEXP ins = H(Rf_allocVector(VECSXP, b.instrs.size()));
      for (size_t j = 0; j < b.instrs.size(); ++j) SET_VECTOR_ELT(ins, j, instr_list(b.instrs[j]));
      LB bl;
      bl.add("id", H(bname(F.ids[p])));
      bl.add("instrs", ins);
      bl.add("term", term_list(b.term));
      bl.add("loop", b.loop == 0 ? R_NilValue : H(mk_int(b.loop)));
      SET_VECTOR_ELT(blocks, p, bl.make());
      SET_STRING_ELT(bnames, p, Rf_mkChar(block_name(F.ids[p]).c_str()));
    }
    Rf_setAttrib(blocks, R_NamesSymbol, bnames);
    SEXP loops = H(Rf_allocVector(VECSXP, L.loops.size()));
    for (size_t j = 0; j < L.loops.size(); ++j) {
      const Loop& lp = L.loops[j];
      LB b;
      b.add("id", H(mk_int(lp.id)));
      b.add("kind", lp.kind);
      b.add("var", lp.var);
      b.add("line", lp.line);
      b.add("head", H(bname(lp.head)));
      b.add("body", H(bname(lp.body)));
      b.add("latch", H(bname(lp.latch)));
      b.add("exit", H(bname(lp.exit)));
      SET_VECTOR_ELT(loops, j, b.make());
    }
    SEXP lid = H(Rf_allocVector(INTSXP, lag_ord.size()));
    SEXP lfn = H(Rf_allocVector(STRSXP, lag_ord.size()));
    SEXP ln = H(Rf_allocVector(INTSXP, lag_ord.size()));
    SEXP lbl = H(Rf_allocVector(STRSXP, lag_ord.size()));
    for (size_t j = 0; j < lag_ord.size(); ++j) {
      int q = lag_ord[j];
      INTEGER(lid)[j] = lag_id[q];
      SET_STRING_ELT(
          lfn, j, TYPEOF(lag_fn[q]) == STRSXP && Rf_xlength(lag_fn[q]) ? STRING_ELT(lag_fn[q], 0) : NA_STRING
      );
      INTEGER(ln)[j] = lag_n[q];
      SET_STRING_ELT(
          lbl, j, seen[lag_block[q]] ? Rf_mkChar(block_name(lag_block[q]).c_str()) : NA_STRING
      );
    }
    LB lags;
    lags.add("id", lid);
    lags.add("fn", lfn);
    lags.add("n", ln);
    lags.add("block", lbl);
    std::vector<int> un;
    for (auto& st : L.starts) {
      if (!seen[st.first] && st.second != NA_INTEGER) un.push_back(st.second);
    }
    std::sort(un.begin(), un.end());
    un.erase(std::unique(un.begin(), un.end()), un.end());
    SEXP unr = H(Rf_allocVector(INTSXP, un.size()));
    for (size_t j = 0; j < un.size(); ++j) INTEGER(unr)[j] = un[j];
    LB ir;
    ir.add("blocks", blocks);
    ir.add("entry", H(bname(entry_b)));
    ir.add("loops", loops);
    ir.add("lag_sites", H(lags.make()));
    ir.add("unreachable", unr);
    cpp11::sexp s_ir = ir.make();
    out.add("ir", s_ir);
    return out.make();
  }
  return out.make();
}
