// The walk of sas_analyze()'s statement and expression annotation (an_stmts(),
// an_expr() in R/analyze.R).
//
// The walker visits statements and expressions in the order the R walker did
// (a node before its children, the children in order, then the node's
// completion) on explicit stacks, and handles the common nodes itself: the
// operators, constants and plain variable references, calls of ordinary
// functions with the right number of arguments, assignments to a variable, IF,
// DO, SELECT and the statements the analysis leaves as they are. Their facts
// are computed here: the types of the operands, the registration of new
// variables (st$info, st$order) and the variables read (st$uses).
//
// Everything that may write to the log, raise a condition or rewrite a node
// in a way only R knows stays in R and is called from here: R/analyze.R's
// an_expr_step() and an_stmt_step_at() for the other nodes, an_call() for the
// other calls, the completions an_binary_done(), an_compare_done(),
// an_match_done() and convert_fn_args() when a conversion or a check is due,
// an_assign_done(), an_cond_check(), expr_type() for the types computed in R
// (PUT, INPUT, SQL), an_fn_facts() for what is known of a function. The
// walker takes a case to R whenever it is not sure the R code would do
// nothing; R then does what it always did.
//
// A callback made while the walker handles a statement itself goes through
// an_at(), which gives a fail-loud condition without a SAS line the line of
// that statement, as an_stmt_step_at() did for the whole step.
//
// Variables registered here enter st$info at once; st$order and st$uses are
// appended before each callback and at the end of the walk. Nodes are copied
// only where a field changes; a node whose children did not change is
// returned as it is (identical() to what the R walker built).
#include <algorithm>
#include <cpp11.hpp>
#include <cstring>
#include <string>
#include <unordered_map>
#include <vector>

namespace {

// ---- R values ---------------------------------------------------------------

bool is_list(SEXP x) { return TYPEOF(x) == VECSXP; }

// x$nm on a list: exact match, else the unique partial match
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

// index of the element named exactly nm, -1 when there is none
R_xlen_t find_exact(SEXP x, const char* nm) {
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  if (names == R_NilValue) return -1;
  R_xlen_t m = Rf_xlength(x);
  for (R_xlen_t i = 0; i < m; ++i) {
    SEXP s = STRING_ELT(names, i);
    if (s != NA_STRING && std::strcmp(CHAR(s), nm) == 0) return i;
  }
  return -1;
}

// x[[nm]] on a list: exact match
SEXP elt2(SEXP x, const char* nm) {
  if (!is_list(x)) return R_NilValue;
  R_xlen_t i = find_exact(x, nm);
  return i < 0 ? R_NilValue : VECTOR_ELT(x, i);
}

// a character scalar equal to s
bool str_is(SEXP x, const char* s) {
  return TYPEOF(x) == STRSXP && Rf_xlength(x) == 1 && STRING_ELT(x, 0) != NA_STRING &&
         std::strcmp(CHAR(STRING_ELT(x, 0)), s) == 0;
}
// the string of a character scalar, NULL otherwise
const char* str1(SEXP x) {
  if (TYPEOF(x) != STRSXP || Rf_xlength(x) != 1 || STRING_ELT(x, 0) == NA_STRING) return nullptr;
  return CHAR(STRING_ELT(x, 0));
}
bool is_true(SEXP x) {
  return TYPEOF(x) == LGLSXP && Rf_xlength(x) == 1 && LOGICAL(x)[0] == TRUE;
}
// only a names attribute, or none: the attributes of a list lapply() returns
bool names_only(SEXP x) {
  SEXP a = ATTRIB(x);
  return a == R_NilValue || (CDR(a) == R_NilValue && TAG(a) == R_NamesSymbol);
}
// is.na() of a scalar type (a character or logical NA)
bool is_na_scalar(SEXP t) {
  return Rf_xlength(t) == 1 && ((TYPEOF(t) == STRSXP && STRING_ELT(t, 0) == NA_STRING) ||
                                (TYPEOF(t) == LGLSXP && LOGICAL(t)[0] == NA_LOGICAL));
}
bool in_set(const char* s, std::initializer_list<const char*> set) {
  for (const char* t : set)
    if (std::strcmp(s, t) == 0) return true;
  return false;
}

// Objects made during the walk, protected until it ends.
struct Keep {
  SEXP v = R_NilValue;
  R_xlen_t n = 0;
  Keep() {
    v = Rf_allocVector(VECSXP, 64);
    R_PreserveObject(v);
  }
  ~Keep() { R_ReleaseObject(v); }
  SEXP operator()(SEXP x) {
    if (n == Rf_xlength(v)) {
      SEXP w = PROTECT(Rf_allocVector(VECSXP, 2 * n));
      for (R_xlen_t i = 0; i < n; ++i) SET_VECTOR_ELT(w, i, VECTOR_ELT(v, i));
      R_PreserveObject(w);
      UNPROTECT(1);
      R_ReleaseObject(v);
      v = w;
    }
    SET_VECTOR_ELT(v, n++, x);
    return x;
  }
};

// `x[name] <- list(v)` (v not NULL) or `x[[name]] <- NULL` (v NULL) on a
// list, as ast_set() and `$<-` do: a new list, attributes kept.
SEXP set_field(Keep& keep, SEXP x, const char* name, SEXP v) {
  R_xlen_t i = find_exact(x, name);
  R_xlen_t n = Rf_xlength(x);
  if (v != R_NilValue && i >= 0) {
    if (VECTOR_ELT(x, i) == v) return x;
    SEXP y = keep(Rf_shallow_duplicate(x));
    SET_VECTOR_ELT(y, i, v);
    return y;
  }
  if (v == R_NilValue && i < 0) return x;
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  R_xlen_t m = v == R_NilValue ? n - 1 : n + 1;
  SEXP y = keep(Rf_allocVector(VECSXP, m));
  SEXP ny = PROTECT(Rf_allocVector(STRSXP, m));
  R_xlen_t k = 0;
  for (R_xlen_t j = 0; j < n; ++j) {
    if (j == i) continue;
    SET_VECTOR_ELT(y, k, VECTOR_ELT(x, j));
    SET_STRING_ELT(ny, k, names == R_NilValue ? R_BlankString : STRING_ELT(names, j));
    ++k;
  }
  if (v != R_NilValue) {
    SET_VECTOR_ELT(y, k, v);
    SET_STRING_ELT(ny, k, Rf_mkChar(name));
  }
  Rf_copyMostAttrib(x, y);
  Rf_setAttrib(y, R_NamesSymbol, ny);
  UNPROTECT(1);
  return y;
}

// The list lapply() gives for the results `vals` of the elements of `orig`
// (its names only); `orig` itself when nothing changed and it has no other
// attribute. `keep_names` FALSE: an unnamed list (lapply over seq_along()).
SEXP relist(Keep& keep, SEXP orig, const std::vector<SEXP>& vals, bool keep_names) {
  R_xlen_t n = static_cast<R_xlen_t>(vals.size());
  SEXP names = orig == R_NilValue ? R_NilValue : Rf_getAttrib(orig, R_NamesSymbol);
  bool same = orig != R_NilValue && Rf_xlength(orig) == n &&
              (keep_names ? names_only(orig) : ATTRIB(orig) == R_NilValue);
  for (R_xlen_t i = 0; same && i < n; ++i) same = VECTOR_ELT(orig, i) == vals[i];
  if (same) return orig;
  SEXP y = keep(Rf_allocVector(VECSXP, n));
  for (R_xlen_t i = 0; i < n; ++i) SET_VECTOR_ELT(y, i, vals[i]);
  if (keep_names && names != R_NilValue) Rf_setAttrib(y, R_NamesSymbol, names);
  return y;
}

// a list of the elements of `x` (a list, or NULL: none)
std::vector<SEXP> elems(SEXP x) {
  std::vector<SEXP> out;
  if (!is_list(x)) return out;
  R_xlen_t n = Rf_xlength(x);
  out.reserve(n);
  for (R_xlen_t i = 0; i < n; ++i) out.push_back(VECTOR_ELT(x, i));
  return out;
}

// ---- the walk -----------------------------------------------------------------

enum Kid { K_EXPR, K_STMT, K_WHEN };
enum Done {
  D_UNARY, D_BINARY, D_COMPARE, D_LIST, D_LHS, D_BETWEEN, D_MATCH, D_INDEX, D_CALL,
  D_ROPEN, D_IF, D_DO, D_SELECT, D_WHEN
};

struct Frame {
  Done done;
  SEXP node;  // the node being completed (or the R closure for D_ROPEN)
  std::vector<SEXP> kids;
  std::vector<SEXP> vals;
  Kid kind = K_EXPR;
  size_t i = 0;
  // D_IF: has ELSE; D_SELECT: number of WHEN clauses, has OTHERWISE;
  // D_DO: the loop depth added; D_LIST/D_INDEX: the field
  bool flag = false;
  int num = 0;
  const char* field = nullptr;
  SEXP scope = R_NilValue;  // the SAS line of the R callbacks of the completion
};

struct Walker {
  SEXP st, facts, ns, info;
  bool info_env, data_ctx;
  Keep keep;
  std::vector<SEXP> pend_order, pend_uses;  // CHARSXPs
  SEXP sym_order, sym_uses, sym_info, sym_arrays, sym_loop;

  Walker(SEXP st_, SEXP facts_) : st(st_), facts(facts_) {
    ns = R_FindNamespace(Rf_mkString("sasonr"));
    sym_order = Rf_install("order");
    sym_uses = Rf_install("uses");
    sym_info = Rf_install("info");
    sym_arrays = Rf_install("arrays");
    sym_loop = Rf_install("loop_depth");
    info = get(sym_info);
    info_env = TYPEOF(info) == ENVSXP;
    data_ctx = str_is(get(Rf_install("context")), "data");
  }

  SEXP get(SEXP sym) {
    SEXP v = Rf_findVarInFrame3(st, sym, TRUE);
    if (v == R_UnboundValue) return R_NilValue;
    if (TYPEOF(v) == PROMSXP) v = Rf_eval(v, st);
    return v;
  }

  // st$info[[name]] (NULL when absent)
  SEXP info_get(SEXP ch) {
    if (info_env) {
      SEXP v = Rf_findVarInFrame3(info, Rf_installTrChar(ch), TRUE);
      return v == R_UnboundValue ? R_NilValue : v;
    }
    return elt2(info, CHAR(ch));
  }

  // st$order and st$uses with the pending names appended
  static SEXP append(SEXP old, const std::vector<SEXP>& add) {
    R_xlen_t n = TYPEOF(old) == STRSXP ? Rf_xlength(old) : 0;
    SEXP y = PROTECT(Rf_allocVector(STRSXP, n + add.size()));
    for (R_xlen_t i = 0; i < n; ++i) SET_STRING_ELT(y, i, STRING_ELT(old, i));
    for (size_t k = 0; k < add.size(); ++k) SET_STRING_ELT(y, n + k, add[k]);
    UNPROTECT(1);
    return y;
  }
  void flush() {
    if (!pend_order.empty()) {
      SEXP old = get(sym_order);
      if (old != R_NilValue && (TYPEOF(old) != STRSXP || ATTRIB(old) != R_NilValue))
        cpp11::stop("an_walk: st$order is not a plain character vector");
      Rf_defineVar(sym_order, append(old, pend_order), st);
      pend_order.clear();
    }
    if (!pend_uses.empty()) {
      SEXP old = get(sym_uses);
      if (old != R_NilValue && (TYPEOF(old) != STRSXP || ATTRIB(old) != R_NilValue))
        cpp11::stop("an_walk: st$uses is not a plain character vector");
      Rf_defineVar(sym_uses, append(old, pend_uses), st);
      pend_uses.clear();
    }
  }

  // the length of st$order with the pending names
  size_t order_len() {
    SEXP o = get(sym_order);
    size_t n = TYPEOF(o) == STRSXP ? static_cast<size_t>(Rf_xlength(o)) : 0;
    return n + pend_order.size();
  }

  // moves the name `ch` registered at or after position `at` of the order
  // (st$order, then the pending names) to position `at`
  void order_move(SEXP ch, size_t at) {
    SEXP o = get(sym_order);
    size_t nf = TYPEOF(o) == STRSXP ? static_cast<size_t>(Rf_xlength(o)) : 0;
    if (at >= nf) {
      size_t a = at - nf;
      for (size_t k = a; k < pend_order.size(); ++k) {
        if (pend_order[k] != ch) continue;
        for (; k > a; --k) pend_order[k] = pend_order[k - 1];
        pend_order[a] = ch;
        return;
      }
      return;
    }
    // registered in R during the walk (rare): rewrite st$order
    flush();
    o = get(sym_order);
    R_xlen_t n = Rf_xlength(o);
    R_xlen_t k = static_cast<R_xlen_t>(at);
    while (k < n && STRING_ELT(o, k) != ch) ++k;
    if (k >= n || k == static_cast<R_xlen_t>(at)) return;
    SEXP y = PROTECT(Rf_duplicate(o));
    for (; k > static_cast<R_xlen_t>(at); --k) SET_STRING_ELT(y, k, STRING_ELT(o, k - 1));
    SET_STRING_ELT(y, at, ch);
    Rf_defineVar(sym_order, y, st);
    UNPROTECT(1);
  }

  // f(args...) in R; through an_at() when `scope` (a SAS line) is set
  SEXP call(const char* f, SEXP scope, std::initializer_list<SEXP> args) {
    flush();
    SEXP fs = Rf_install(f);
    SEXP c;
    if (scope != R_NilValue) {
      c = PROTECT(Rf_allocVector(LANGSXP, 3 + args.size()));
      SETCAR(c, Rf_install("an_at"));
      SETCADR(c, scope);
      SETCADDR(c, fs);
      SEXP p = CDR(CDDR(c));
      for (SEXP a : args) {
        SETCAR(p, a);
        p = CDR(p);
      }
    } else {
      c = PROTECT(Rf_allocVector(LANGSXP, 1 + args.size()));
      SETCAR(c, fs);
      SEXP p = CDR(c);
      for (SEXP a : args) {
        SETCAR(p, a);
        p = CDR(p);
      }
    }
    SEXP r = keep(cpp11::safe[Rf_eval](c, ns));
    UNPROTECT(1);
    return r;
  }
  // an R closure applied to the list of results (the `done` of ast_open())
  SEXP call_done(SEXP done, const std::vector<SEXP>& vals, SEXP scope) {
    SEXP v = PROTECT(Rf_allocVector(VECSXP, vals.size()));
    for (size_t i = 0; i < vals.size(); ++i) SET_VECTOR_ELT(v, i, vals[i]);
    flush();
    SEXP r;
    if (scope != R_NilValue) {
      SEXP c = PROTECT(Rf_lang4(Rf_install("an_at"), scope, done, v));
      r = keep(cpp11::safe[Rf_eval](c, ns));
      UNPROTECT(1);
    } else {
      SEXP c = PROTECT(Rf_lang2(done, v));
      r = keep(cpp11::safe[Rf_eval](c, ns));
      UNPROTECT(1);
    }
    UNPROTECT(1);
    return r;
  }

  // ---- what is known of a function (an_fn_facts() in R, once per name) ----

  // list(ok, fast, lag, ret, has_sas_n, smin, smax, fmin, fmax, fixed, rtypes)
  SEXP fn_facts(SEXP name_ch) {
    SEXP v = Rf_findVarInFrame3(facts, Rf_installTrChar(name_ch), TRUE);
    if (v != R_UnboundValue) return v;
    SEXP nm = PROTECT(Rf_ScalarString(name_ch));
    SEXP r = call("an_fn_facts", R_NilValue, {nm, facts});
    UNPROTECT(1);
    return r;
  }
  static bool fact_lgl(SEXP f, int i) { return is_true(VECTOR_ELT(f, i)); }
  static double fact_dbl(SEXP f, int i) { return REAL(VECTOR_ELT(f, i))[0]; }

  // ---- types: 'c' character, 'n' numeric, '?' R decides (expr_type()) ----

  // R's expr_type() reads the bytes of the quoted strings it reaches
  // (chr_bytes(), which fails loud on text that is not valid UTF-8): a
  // string other than plain ASCII on that path leaves the type to R
  bool ascii_path(SEXP e) {
    std::vector<SEXP> todo{e};
    while (!todo.empty()) {
      SEXP x = todo.back();
      todo.pop_back();
      if (!is_list(x) || dollar(x, "sql_type") != R_NilValue) continue;
      const char* node = str1(dollar(x, "node"));
      if (!node) continue;
      if (std::strcmp(node, "str") == 0) {
        SEXP v = dollar(x, "value");
        if (TYPEOF(v) != STRSXP || Rf_xlength(v) != 1 || STRING_ELT(v, 0) == NA_STRING) return false;
        for (const unsigned char* c = reinterpret_cast<const unsigned char*>(CHAR(STRING_ELT(v, 0))); *c; ++c)
          if (*c >= 0x80) return false;
      } else if (std::strcmp(node, "binary") == 0) {
        if (str_is(dollar(x, "op"), "||")) {
          todo.push_back(dollar(x, "lhs"));
          todo.push_back(dollar(x, "rhs"));
        }
      } else if (std::strcmp(node, "call") == 0) {
        SEXP nm = dollar(x, "name");
        const char* fn = str1(nm);
        if (!fn || !*fn || std::strcmp(fn, "put") == 0 || std::strcmp(fn, "input") == 0) return false;
        SEXP f = fn_facts(STRING_ELT(nm, 0));
        if (!fact_lgl(f, 0)) return false;
        if (str_is(VECTOR_ELT(f, 2), "lag") || fact_lgl(f, 11)) {
          SEXP args = dollar(x, "args");
          if (!is_list(args) || Rf_xlength(args) < 1) return false;
          todo.push_back(VECTOR_ELT(args, 0));
        }
      }
    }
    return true;
  }

  char type_of(SEXP e) { return ascii_path(e) ? type_shallow(e) : '?'; }

  char type_shallow(SEXP e) {
    for (int depth = 0; depth < 10000; ++depth) {
      if (!is_list(e)) return '?';
      if (dollar(e, "sql_type") != R_NilValue) return '?';
      const char* node = str1(dollar(e, "node"));
      if (!node) return '?';
      if (std::strcmp(node, "str") == 0) return 'c';
      if (std::strcmp(node, "var") == 0) {
        SEXP nm = dollar(e, "name");
        const char* s = str1(nm);
        if (!s || !*s) return '?';
        SEXP inf = info_get(STRING_ELT(nm, 0));
        if (inf == R_NilValue) return 'n';
        SEXP t = dollar(inf, "type");
        return (str_is(t, "char") && ATTRIB(t) == R_NilValue) ? 'c' : 'n';
      }
      if (std::strcmp(node, "array_ref") == 0) {
        const char* s = str1(dollar(e, "name"));
        if (!s) return '?';
        SEXP arr = elt2(get(sym_arrays), s);
        if (!is_list(arr)) return '?';
        SEXP t = dollar(arr, "type");
        if (TYPEOF(t) != STRSXP || Rf_xlength(t) != 1 || STRING_ELT(t, 0) == NA_STRING) return '?';
        return std::strcmp(CHAR(STRING_ELT(t, 0)), "char") == 0 ? 'c' : 'n';
      }
      if (std::strcmp(node, "binary") == 0) {
        const char* op = str1(dollar(e, "op"));
        if (!op) return '?';
        return std::strcmp(op, "||") == 0 ? 'c' : 'n';
      }
      if (std::strcmp(node, "call") == 0) {
        SEXP nm = dollar(e, "name");
        const char* s = str1(nm);
        if (!s || !*s) return '?';
        if (std::strcmp(s, "put") == 0 || std::strcmp(s, "input") == 0) return '?';
        SEXP f = fn_facts(STRING_ELT(nm, 0));
        if (!fact_lgl(f, 0)) return '?';
        const char* lag = str1(VECTOR_ELT(f, 2));
        if (std::strcmp(lag, "dif") == 0) return 'n';
        if (std::strcmp(lag, "lag") == 0) {
          SEXP args = dollar(e, "args");
          if (!is_list(args) || Rf_xlength(args) < 1) return '?';
          e = VECTOR_ELT(args, 0);
          continue;
        }
        const char* ret = str1(VECTOR_ELT(f, 3));
        return std::strcmp(ret, "num") == 0 ? 'n' : std::strcmp(ret, "char") == 0 ? 'c' : '?';
      }
      return 'n';
    }
    return '?';
  }

  // ---- variables ------------------------------------------------------------

  // reg_var(st, name, type, len, kind, disp, retained = FALSE, init = NULL)
  // for `type` NA or "num"
  void reg_var(SEXP name_ch, SEXP type, SEXP len, SEXP disp) {
    SEXP inf = info_get(name_ch);
    SEXP out;
    if (inf == R_NilValue) {
      pend_order.push_back(name_ch);
      keep(name_ch);
      out = PROTECT(Rf_allocVector(VECSXP, 6));
      SEXP nm = PROTECT(Rf_allocVector(STRSXP, 6));
      const char* f[] = {"type", "len", "kind", "disp", "retained", "init"};
      for (int i = 0; i < 6; ++i) SET_STRING_ELT(nm, i, Rf_mkChar(f[i]));
      SET_VECTOR_ELT(out, 0, type);
      SET_VECTOR_ELT(out, 1, len);
      SET_VECTOR_ELT(out, 2, Rf_mkString("data"));
      SET_VECTOR_ELT(out, 3, disp);
      SET_VECTOR_ELT(out, 4, Rf_ScalarLogical(FALSE));
      Rf_setAttrib(out, R_NamesSymbol, nm);
      UNPROTECT(1);
    } else {
      out = PROTECT(set_field(keep, inf, "label_only", R_NilValue));
      SEXP t = dollar(out, "type");
      bool na = is_na_scalar(t);
      if (Rf_xlength(t) != 1 || !(TYPEOF(t) == STRSXP || TYPEOF(t) == LGLSXP))
        cpp11::stop("an_walk: unexpected type of variable %s", CHAR(name_ch));
      if (na && STRING_ELT(type, 0) != NA_STRING) {
        out = set_field(keep, out, "type", type);
        out = set_field(keep, out, "len", len);
      }
      if (out == inf) {
        UNPROTECT(1);
        return;
      }
    }
    if (info_env) {
      Rf_defineVar(Rf_installTrChar(name_ch), out, info);
    } else {
      UNPROTECT(1);
      cpp11::stop("an_walk: variables of a state without an environment of variables");
    }
    UNPROTECT(1);
  }

  // ---- expressions -----------------------------------------------------------

  // the first part of a node: a value (finished), or a frame pushed on `fs`
  SEXP step_expr(SEXP e, std::vector<Frame>& fs, bool& opened, SEXP scope) {
    opened = false;
    if (e == R_NilValue) return e;
    if (!is_list(e)) return step_expr_r(e, fs, opened, scope);
    const char* node = str1(dollar(e, "node"));
    if (!node) return step_expr_r(e, fs, opened, scope);
    auto open = [&](Done d, std::vector<SEXP> kids) {
      Frame f;
      f.done = d;
      f.node = e;
      f.kids = std::move(kids);
      f.vals.assign(f.kids.size(), R_NilValue);
      f.kind = K_EXPR;
      f.scope = scope;
      fs.push_back(std::move(f));
      opened = true;
      return R_NilValue;
    };
    switch (node[0]) {
      case 'v':
        if (std::strcmp(node, "var") == 0) {
          SEXP nm = dollar(e, "name");
          const char* s = str1(nm);
          if (!s || !*s || !info_env || in_set(s, {"_infile_", "_cmd_", "_msg_", "_iorc_", "_n_", "_error_"}) ||
              std::strncmp(s, "first.", 6) == 0 || std::strncmp(s, "last.", 5) == 0)
            return step_expr_r(e, fs, opened, scope);
          SEXP ch = STRING_ELT(nm, 0);
          if (info_get(ch) == R_NilValue) {
            SEXP disp = dollar(e, "text");
            if (disp == R_NilValue) disp = nm;
            reg_var(ch, PROTECT(Rf_ScalarString(NA_STRING)), PROTECT(Rf_ScalarInteger(NA_INTEGER)), disp);
            UNPROTECT(2);
          }
          pend_uses.push_back(ch);
          keep(nm);
          return e;
        }
        break;
      case 'a':
        if (std::strcmp(node, "array_ref") == 0) {
          const char* s = str1(dollar(e, "name"));
          SEXP arr = s ? elt2(get(sym_arrays), s) : R_NilValue;
          if (!is_list(arr)) return step_expr_r(e, fs, opened, scope);
          R_xlen_t nd = Rf_xlength(dollar(arr, "dims"));
          if (nd < 1) nd = 1;
          SEXP idx = dollar(e, "index");
          if (Rf_xlength(idx) != nd || !(is_list(idx) || idx == R_NilValue))
            return step_expr_r(e, fs, opened, scope);
          open(D_INDEX, elems(idx));
          fs.back().field = "index";
          return R_NilValue;
        }
        break;
      case 'u':
        if (std::strcmp(node, "unary") == 0) return open(D_UNARY, {dollar(e, "arg")});
        break;
      case 'b':
        if (std::strcmp(node, "binary") == 0) return open(D_BINARY, {dollar(e, "lhs"), dollar(e, "rhs")});
        if (std::strcmp(node, "between") == 0)
          return open(D_BETWEEN, {dollar(e, "lhs"), dollar(e, "lo"), dollar(e, "hi")});
        break;
      case 'c':
        if (std::strcmp(node, "compare") == 0) return open(D_COMPARE, {dollar(e, "lhs"), dollar(e, "rhs")});
        if (std::strcmp(node, "chain") == 0) {
          SEXP a = dollar(e, "args");
          if (!(is_list(a) || a == R_NilValue)) cpp11::stop("an_walk: the arguments of a chain are not a list");
          open(D_LIST, elems(a));
          fs.back().field = "args";
          return R_NilValue;
        }
        if (std::strcmp(node, "contains") == 0) return open(D_MATCH, {dollar(e, "lhs"), dollar(e, "rhs")});
        if (std::strcmp(node, "call") == 0) return step_call(e, fs, opened, scope);
        break;
      case 'i':
        if (std::strcmp(node, "in") == 0 || std::strcmp(node, "is_missing") == 0)
          return open(D_LHS, {dollar(e, "lhs")});
        break;
      case 'l':
        if (std::strcmp(node, "like") == 0) return open(D_MATCH, {dollar(e, "lhs"), dollar(e, "rhs")});
        break;
      case 'm':
        if (std::strcmp(node, "method") == 0) return step_expr_r(e, fs, opened, scope);
        break;
      case 'o':
        if (std::strcmp(node, "obj_attr") == 0 || std::strcmp(node, "of") == 0)
          return step_expr_r(e, fs, opened, scope);
        break;
    }
    return e;
  }

  // an_expr_step() in R: a value, or ast_open() (kids are expressions)
  SEXP step_expr_r(SEXP e, std::vector<Frame>& fs, bool& opened, SEXP scope) {
    SEXP r = call("an_expr_step", scope, {e, st});
    return take_open(r, fs, opened, K_EXPR, scope);
  }

  SEXP take_open(SEXP r, std::vector<Frame>& fs, bool& opened, Kid kind, SEXP scope) {
    opened = false;
    if (Rf_inherits(r, "sasonr_ast_open")) {
      Frame f;
      f.done = D_ROPEN;
      f.node = dollar(r, "done");
      f.kids = elems(dollar(r, "kids"));
      f.vals.assign(f.kids.size(), R_NilValue);
      f.kind = kind;
      // the completion of an expression runs inside the statement's step
      f.scope = kind == K_EXPR ? scope : R_NilValue;
      fs.push_back(std::move(f));
      opened = true;
      return R_NilValue;
    }
    return r;
  }

  // A call of an ordinary function with an accepted number of arguments and
  // no OF list: its arguments here, the rest of an_call() in R.
  SEXP step_call(SEXP e, std::vector<Frame>& fs, bool& opened, SEXP scope) {
    SEXP nm = dollar(e, "name");
    const char* s = str1(nm);
    SEXP args = dollar(e, "args");
    if (!data_ctx || !s || !*s || is_true(dollar(e, "construct")) || !is_list(args) ||
        find_exact(e, "args") < 0)
      return call("an_call", scope, {e, st});
    SEXP f = fn_facts(STRING_ELT(nm, 0));
    if (!fact_lgl(f, 0) || !fact_lgl(f, 1)) return call("an_call", scope, {e, st});
    R_xlen_t n = Rf_xlength(args);
    for (R_xlen_t i = 0; i < n; ++i) {
      SEXP an = dollar(VECTOR_ELT(args, i), "node");
      if (!str1(an) || str_is(an, "of")) return call("an_call", scope, {e, st});
    }
    double dn = static_cast<double>(n);
    if (fact_lgl(f, 4)) {
      double smin = fact_dbl(f, 5), smax = fact_dbl(f, 6);
      if (ISNAN(smin) || (!ISNAN(smax) && dn > smax) || dn < smin) return call("an_call", scope, {e, st});
    }
    if (dn > fact_dbl(f, 8) || dn < fact_dbl(f, 7)) return call("an_call", scope, {e, st});
    Frame fr;
    fr.done = D_CALL;
    fr.node = e;
    fr.kids = elems(args);
    fr.vals.assign(fr.kids.size(), R_NilValue);
    fr.kind = K_EXPR;
    fr.scope = scope;
    fs.push_back(std::move(fr));
    opened = true;
    return R_NilValue;
  }

  // the completion of an expression frame
  SEXP done_expr(Frame& f) {
    SEXP e = f.node;
    switch (f.done) {
      case D_UNARY:
        return set_field(keep, e, "arg", f.vals[0]);
      case D_LHS:
        return set_field(keep, e, "lhs", f.vals[0]);
      case D_BETWEEN:
        e = set_field(keep, e, "lhs", f.vals[0]);
        e = set_field(keep, e, "lo", f.vals[1]);
        return set_field(keep, e, "hi", f.vals[2]);
      case D_LIST:
      case D_INDEX:
        return set_field(keep, e, f.field, relist(keep, dollar(e, f.field), f.vals, true));
      case D_BINARY: {
        e = set_field(keep, e, "lhs", f.vals[0]);
        e = set_field(keep, e, "rhs", f.vals[1]);
        const char* op = str1(dollar(e, "op"));
        bool quiet = false;
        if (data_ctx && op) {
          bool concat = std::strcmp(op, "||") == 0;
          bool arith = in_set(op, {"+", "-", "*", "/", "**", "min", "max", "and", "or"});
          char a = type_of(dollar(e, "lhs")), b = type_of(dollar(e, "rhs"));
          quiet = a != '?' && b != '?' && (!concat || (a == 'c' && b == 'c')) &&
                  (!arith || (a == 'n' && b == 'n'));
        }
        return quiet ? e : call("an_binary_done", f.scope, {e, st});
      }
      case D_COMPARE: {
        e = set_field(keep, e, "lhs", f.vals[0]);
        e = set_field(keep, e, "rhs", f.vals[1]);
        char a = type_of(dollar(e, "lhs")), b = type_of(dollar(e, "rhs"));
        if (a != '?' && a == b) return e;
        return call("an_compare_done", f.scope, {e, st});
      }
      case D_MATCH:
        e = set_field(keep, e, "lhs", f.vals[0]);
        e = set_field(keep, e, "rhs", f.vals[1]);
        return call("an_match_done", f.scope, {e, st});
      case D_CALL:
        return done_call(f);
      case D_ROPEN:
        return call_done(f.node, f.vals, f.scope);
      default:
        cpp11::stop("an_walk: unexpected expression frame");
    }
  }

  // `e$args <- lapply(e$args, an_expr)`, then convert_fn_args() when an
  // argument has the other type than the function expects
  SEXP done_call(Frame& f) {
    SEXP e = f.node;
    SEXP args = relist(keep, dollar(e, "args"), f.vals, true);
    e = set_field(keep, e, "args", args);
    SEXP fa = fn_facts(STRING_ELT(dollar(e, "name"), 0));
    SEXP fixed = VECTOR_ELT(fa, 9), rtypes = VECTOR_ELT(fa, 10);
    if (fixed == R_NilValue && rtypes == R_NilValue) return e;
    R_xlen_t n = Rf_xlength(args);
    R_xlen_t nt = fixed != R_NilValue ? Rf_xlength(fixed) : n;
    R_xlen_t nr = rtypes != R_NilValue ? Rf_xlength(rtypes) : 0;
    for (R_xlen_t k = 0; k < n; ++k) {
      const char* want = nullptr;
      if (fixed != R_NilValue) {
        if (k < nt && STRING_ELT(fixed, k) != NA_STRING) want = CHAR(STRING_ELT(fixed, k));
        // (a declared type other than num or char: R)
        if (want && std::strcmp(want, "num") != 0 && std::strcmp(want, "char") != 0)
          return set_field(keep, e, "args", call("convert_fn_args", f.scope, {e, st}));
      } else {
        SEXP w = STRING_ELT(rtypes, k < nr ? k : nr - 1);
        if (w != NA_STRING) want = CHAR(w);
      }
      if (!want || !(std::strcmp(want, "num") == 0 || std::strcmp(want, "char") == 0)) continue;
      SEXP a = VECTOR_ELT(args, k);
      const char* node = str1(dollar(a, "node"));
      if (node && (std::strcmp(node, "of") == 0 || std::strcmp(node, "omitted") == 0)) continue;
      char have = type_of(a);
      if (have == '?' || have != (want[0] == 'n' ? 'n' : 'c'))
        return set_field(keep, e, "args", call("convert_fn_args", f.scope, {e, st}));
    }
    std::vector<SEXP> v = elems(args);
    return set_field(keep, e, "args", relist(keep, args, v, false));
  }

  // an_expr(): the whole expression
  SEXP walk_expr(SEXP e, SEXP scope) {
    size_t n0 = order_len();
    std::vector<Frame> fs;
    bool opened;
    SEXP r = step_expr(e, fs, opened, scope);
    if (opened) r = run(fs, 0);
    if (order_len() > n0 + 1) order_expr(e, n0);
    return r;
  }

  // The variables of an expression in the order compilation adds them to the
  // PDV: the operands of an operator that are themselves expressions first
  // (left, then right), then its operands that are plain variables, the right
  // one first for arithmetic, logical and concatenation operators, the left
  // one first for comparisons; arguments of functions, subscripts and other
  // nodes from left to right.  An explicit stack (expressions can be deep).
  void expr_vars(SEXP e, std::vector<SEXP>& out) {
    struct It {
      SEXP x;
      bool post;
    };
    std::vector<It> stack{{e, false}};
    auto is_var = [](SEXP x) { return is_list(x) && str_is(dollar(x, "node"), "var"); };
    auto var_ch = [](SEXP x) {
      SEXP nm = dollar(x, "name");
      return TYPEOF(nm) == STRSXP && Rf_xlength(nm) == 1 ? STRING_ELT(nm, 0) : R_NilValue;
    };
    while (!stack.empty()) {
      It it = stack.back();
      stack.pop_back();
      SEXP x = it.x;
      if (!is_list(x)) continue;
      const char* node = str1(dollar(x, "node"));
      if (!node) {
        // a list of expressions (arguments, subscripts)
        std::vector<SEXP> k = elems(x);
        for (size_t i = k.size(); i-- > 0;) stack.push_back({k[i], false});
        continue;
      }
      bool bin = std::strcmp(node, "binary") == 0, cmp = std::strcmp(node, "compare") == 0;
      if (it.post) {
        SEXP l = dollar(x, "lhs"), r = dollar(x, "rhs");
        SEXP first = bin ? r : l, second = bin ? l : r;
        if (is_var(first) && var_ch(first) != R_NilValue) out.push_back(var_ch(first));
        if (is_var(second) && var_ch(second) != R_NilValue) out.push_back(var_ch(second));
        continue;
      }
      if (std::strcmp(node, "var") == 0) {
        if (var_ch(x) != R_NilValue) out.push_back(var_ch(x));
        continue;
      }
      if (bin || cmp) {
        SEXP l = dollar(x, "lhs"), r = dollar(x, "rhs");
        stack.push_back({x, true});
        if (!is_var(r)) stack.push_back({r, false});
        if (!is_var(l)) stack.push_back({l, false});
        continue;
      }
      std::vector<SEXP> k;
      if (std::strcmp(node, "unary") == 0) {
        k = {dollar(x, "arg")};
      } else if (std::strcmp(node, "between") == 0) {
        k = {dollar(x, "lhs"), dollar(x, "lo"), dollar(x, "hi")};
      } else if (in_set(node, {"in", "is_missing"})) {
        k = {dollar(x, "lhs")};
      } else if (in_set(node, {"contains", "like"})) {
        k = {dollar(x, "lhs"), dollar(x, "rhs")};
      } else if (in_set(node, {"chain", "call"})) {
        k = {dollar(x, "args")};
      } else if (std::strcmp(node, "array_ref") == 0) {
        k = {dollar(x, "index")};
      }
      for (size_t i = k.size(); i-- > 0;) stack.push_back({k[i], false});
    }
  }

  // puts the names added to the order at or after position `n0` while the
  // expression `e` was walked into the order of expr_vars() (names it does
  // not list keep their places after the others)
  void order_expr(SEXP e, size_t n0) {
    std::vector<SEXP> seq;
    expr_vars(e, seq);
    std::unordered_map<SEXP, size_t> first;
    for (size_t i = 0; i < seq.size(); ++i) first.emplace(seq[i], i);
    auto rank = [&](SEXP ch) {
      auto f = first.find(ch);
      return f == first.end() ? seq.size() : f->second;
    };
    auto sort_seg = [&](std::vector<SEXP>& v) {
      std::stable_sort(v.begin(), v.end(), [&](SEXP a, SEXP b) { return rank(a) < rank(b); });
    };
    SEXP o = get(sym_order);
    size_t nf = TYPEOF(o) == STRSXP ? static_cast<size_t>(Rf_xlength(o)) : 0;
    if (n0 >= nf) {
      std::vector<SEXP> seg(pend_order.begin() + (n0 - nf), pend_order.end());
      sort_seg(seg);
      std::copy(seg.begin(), seg.end(), pend_order.begin() + (n0 - nf));
      return;
    }
    // names registered in R during the walk: rewrite st$order
    flush();
    o = get(sym_order);
    R_xlen_t n = Rf_xlength(o);
    std::vector<SEXP> seg;
    for (R_xlen_t i = static_cast<R_xlen_t>(n0); i < n; ++i) seg.push_back(STRING_ELT(o, i));
    sort_seg(seg);
    SEXP y = PROTECT(Rf_duplicate(o));
    for (size_t i = 0; i < seg.size(); ++i) SET_STRING_ELT(y, static_cast<R_xlen_t>(n0 + i), seg[i]);
    Rf_defineVar(sym_order, y, st);
    UNPROTECT(1);
  }

  // ---- statements --------------------------------------------------------------

  SEXP line_of(SEXP x) {
    SEXP ln = dollar(x, "line");
    if (ln == R_NilValue) ln = dollar(dollar(x, "w"), "line");
    if ((TYPEOF(ln) == INTSXP || TYPEOF(ln) == REALSXP) && Rf_xlength(ln) == 1 &&
        !Rf_isFactor(ln)) {
      if (TYPEOF(ln) == INTSXP)
        return INTEGER(ln)[0] == NA_INTEGER ? R_NilValue : keep(Rf_ScalarInteger(INTEGER(ln)[0]));
      double v = REAL(ln)[0];
      if (ISNAN(v)) return R_NilValue;
      return keep(Rf_ScalarInteger(static_cast<int>(v)));
    }
    return R_NilValue;
  }

  SEXP loop_add(int d) {
    SEXP v = get(sym_loop);
    SEXP r;
    if (TYPEOF(v) == INTSXP && Rf_xlength(v) == 1 && INTEGER(v)[0] != NA_INTEGER)
      r = Rf_ScalarInteger(INTEGER(v)[0] + d);
    else if (TYPEOF(v) == REALSXP && Rf_xlength(v) == 1)
      r = Rf_ScalarReal(REAL(v)[0] + d);
    else
      cpp11::stop("an_walk: unexpected loop depth");
    Rf_defineVar(sym_loop, r, st);
    return r;
  }
  double loop_depth() {
    SEXP v = get(sym_loop);
    if (TYPEOF(v) == INTSXP && Rf_xlength(v) == 1) return INTEGER(v)[0] == NA_INTEGER ? NAN : INTEGER(v)[0];
    if (TYPEOF(v) == REALSXP && Rf_xlength(v) == 1) return REAL(v)[0];
    return NAN;
  }

  // R's step of a statement: an_stmt_step_at() (its own line)
  SEXP step_stmt_r(SEXP x, std::vector<Frame>& fs, bool& opened) {
    SEXP r = call("an_stmt_step_at", R_NilValue, {x, st});
    if (Rf_inherits(r, "sasonr_an_redo")) return step_stmt(dollar(r, "s"), fs, opened);
    return take_open(r, fs, opened, K_STMT, R_NilValue);
  }

  // an IF condition: an_cond() (a character condition fails loud in R)
  SEXP cond(SEXP c, SEXP scope, SEXP line) {
    SEXP e = walk_expr(c, scope);
    if (type_of(e) != 'n') call("an_cond_check", scope, {e, st, line});
    return e;
  }

  SEXP step_stmt(SEXP s, std::vector<Frame>& fs, bool& opened) {
    opened = false;
    if (!is_list(s)) return step_stmt_r(s, fs, opened);
    const char* k = str1(dollar(s, "stmt"));
    if (!k) return step_stmt_r(s, fs, opened);
    SEXP scope = line_of(s);
    SEXP line = dollar(s, "line");
    auto push = [&](Done d, std::vector<SEXP> kids, Kid kind) {
      Frame f;
      f.done = d;
      f.node = s;
      f.kids = std::move(kids);
      f.vals.assign(f.kids.size(), R_NilValue);
      f.kind = kind;
      fs.push_back(std::move(f));
      opened = true;
    };
    if (in_set(k, {"output", "delete", "null", "keep", "drop", "rename", "by", "file"})) return s;
    if (std::strcmp(k, "leave") == 0 || std::strcmp(k, "continue") == 0) {
      double d = loop_depth();
      if (ISNAN(d) || d == 0) return step_stmt_r(s, fs, opened);
      return s;
    }
    if (std::strcmp(k, "assign") == 0) {
      SEXP tg = dollar(s, "target");
      const char* tn = str1(dollar(tg, "name"));
      if (!str_is(dollar(tg, "node"), "var") || (tn && in_set(tn, {"_n_", "_error_"})))
        return step_stmt_r(s, fs, opened);
      if (!tn || !*tn || !info_env) cpp11::stop("an_walk: an assignment to a variable without a name");
      SEXP nm = dollar(tg, "name");
      SEXP ch = STRING_ELT(nm, 0);
      bool existed = info_get(ch) != R_NilValue;
      // a new target joins the PDV before the variables first seen in its
      // value (compilation reads the target first)
      size_t n_before = existed ? 0 : order_len();
      SEXP na_t = PROTECT(Rf_ScalarString(NA_STRING));
      SEXP na_l = PROTECT(Rf_ScalarInteger(NA_INTEGER));
      SEXP num = PROTECT(Rf_mkString("num"));
      s = set_field(keep, s, "value", walk_expr(dollar(s, "value"), scope));
      if (!existed) {
        SEXP inf = info_get(ch);
        if (inf != R_NilValue) {
          if (is_na_scalar(dollar(inf, "type"))) reg_var(ch, num, na_l, nm);
        }
      }
      SEXP disp = dollar(tg, "text");
      reg_var(ch, na_t, na_l, disp == R_NilValue ? nm : disp);
      if (!existed) order_move(ch, n_before);
      // assign_target_type(): a new variable takes the value's type; a value
      // of the other type is converted (R)
      SEXP inf = info_get(ch);
      SEXP t = dollar(inf, "type");
      SEXP value = dollar(s, "value");
      char vt = type_of(value);
      bool t_na = is_na_scalar(t);
      bool in_r = true;
      if (vt == 'n' && t_na) {
        reg_var(ch, num, na_l, nm);
        in_r = false;
      } else if (vt != '?' && !t_na && TYPEOF(t) == STRSXP && Rf_xlength(t) == 1) {
        in_r = std::strcmp(CHAR(STRING_ELT(t, 0)), vt == 'c' ? "char" : "num") != 0;
      }
      // CATX & co. write into a buffer as long as the target (R)
      if (!in_r && str_is(dollar(value, "node"), "call")) {
        const char* fn = str1(dollar(value, "name"));
        in_r = fn && in_set(fn, {"catx", "cat", "cats", "catt"});
      }
      UNPROTECT(3);
      if (in_r) s = call("an_assign_done", scope, {s, st});
      return s;
    }
    if (std::strcmp(k, "if") == 0) {
      s = set_field(keep, s, "cond", cond(dollar(s, "cond"), scope, line));
      SEXP el = elt2(s, "else");
      std::vector<SEXP> kids{dollar(s, "then")};
      if (el != R_NilValue) kids.push_back(el);
      push(D_IF, kids, K_STMT);
      fs.back().flag = el != R_NilValue;
      fs.back().node = s;
      return R_NilValue;
    }
    if (std::strcmp(k, "subset_if") == 0) {
      SEXP c = dollar(s, "cond");
      SEXP v = is_true(dollar(s, "ref_only")) ? walk_expr(c, scope) : cond(c, scope, line);
      return set_field(keep, s, "cond", v);
    }
    if (std::strcmp(k, "do") == 0) {
      const char* kind = str1(dollar(s, "kind"));
      if (!kind) return step_stmt_r(s, fs, opened);
      if (std::strcmp(kind, "iter") == 0) {
        SEXP v = dollar(s, "var");
        const char* vn = str1(v);
        if (!vn || !*vn || !info_env) cpp11::stop("an_walk: an iterative DO without its variable");
        SEXP num = PROTECT(Rf_mkString("num"));
        SEXP na_l = PROTECT(Rf_ScalarInteger(NA_INTEGER));
        reg_var(STRING_ELT(v, 0), num, na_l, dollar(s, "var_text"));
        UNPROTECT(2);
        s = set_field(keep, s, "from", walk_expr(dollar(s, "from"), scope));
        s = set_field(keep, s, "to", walk_expr(dollar(s, "to"), scope));
        s = set_field(keep, s, "by", walk_expr(dollar(s, "by"), scope));
        SEXP wu = dollar(s, "while_until");
        if (wu != R_NilValue) {
          if (!is_list(wu)) return step_stmt_r(s, fs, opened);
          wu = set_field(keep, wu, "cond", walk_expr(dollar(wu, "cond"), scope));
          s = set_field(keep, s, "while_until", wu);
        }
      } else if (std::strcmp(kind, "while") == 0 || std::strcmp(kind, "until") == 0) {
        s = set_field(keep, s, "cond", walk_expr(dollar(s, "cond"), scope));
      } else if (std::strcmp(kind, "block") != 0) {
        return step_stmt_r(s, fs, opened);
      }
      int inc = std::strcmp(kind, "block") != 0 ? 1 : 0;
      SEXP body = dollar(s, "body");
      if (!(is_list(body) || body == R_NilValue)) cpp11::stop("an_walk: the body of a DO is not a list");
      if (inc) loop_add(1);
      push(D_DO, elems(body), K_STMT);
      fs.back().num = inc;
      fs.back().node = s;
      return R_NilValue;
    }
    if (std::strcmp(k, "select") == 0) {
      SEXP whens = dollar(s, "whens");
      if (!(is_list(whens) || whens == R_NilValue)) cpp11::stop("an_walk: the WHEN clauses are not a list");
      s = set_field(keep, s, "expr", walk_expr(dollar(s, "expr"), scope));
      whens = dollar(s, "whens");
      SEXP oth = dollar(s, "otherwise");
      std::vector<SEXP> kids = elems(whens);
      int nw = static_cast<int>(kids.size());
      if (oth != R_NilValue) kids.push_back(oth);
      push(D_SELECT, kids, K_WHEN);
      fs.back().num = nw;
      fs.back().flag = oth != R_NilValue;
      fs.back().node = s;
      return R_NilValue;
    }
    return step_stmt_r(s, fs, opened);
  }

  // a WHEN clause of a SELECT statement: its values, then its statement
  SEXP step_when(SEXP w, std::vector<Frame>& fs, bool& opened) {
    opened = false;
    SEXP scope = line_of(w);
    SEXP vals = dollar(w, "values");
    if (!(is_list(vals) || vals == R_NilValue)) cpp11::stop("an_walk: WHEN values are not a list");
    std::vector<SEXP> kids = elems(vals), out;
    for (SEXP v : kids) out.push_back(walk_expr(v, scope));
    w = set_field(keep, w, "values", relist(keep, vals, out, true));
    Frame f;
    f.done = D_WHEN;
    f.node = w;
    f.kids = {dollar(w, "body")};
    f.vals.assign(1, R_NilValue);
    f.kind = K_STMT;
    fs.push_back(std::move(f));
    opened = true;
    return R_NilValue;
  }

  SEXP done_stmt(Frame& f) {
    SEXP s = f.node;
    switch (f.done) {
      case D_IF:
        s = set_field(keep, s, "then", f.vals[0]);
        if (f.flag) s = set_field(keep, s, "else", f.vals[1]);
        return s;
      case D_DO: {
        s = set_field(keep, s, "body", relist(keep, dollar(s, "body"), f.vals, true));
        if (f.num) loop_add(-1);
        return s;
      }
      case D_SELECT: {
        std::vector<SEXP> w(f.vals.begin(), f.vals.begin() + f.num);
        s = set_field(keep, s, "whens", relist(keep, dollar(s, "whens"), w, true));
        if (f.flag) s = set_field(keep, s, "otherwise", f.vals[f.num]);
        return s;
      }
      case D_WHEN:
        return set_field(keep, s, "body", f.vals[0]);
      case D_ROPEN:
        return call_done(f.node, f.vals, R_NilValue);
      default:
        cpp11::stop("an_walk: unexpected statement frame");
    }
  }

  // runs the frames above `base` to the end; the value of the frame at `base`
  SEXP run(std::vector<Frame>& fs, size_t base) {
    for (;;) {
      Frame& f = fs.back();
      if (f.i < f.kids.size()) {
        size_t i = f.i++;
        SEXP kid = f.kids[i];
        Kid kind = f.kind;
        SEXP scope = f.scope;
        bool opened;
        SEXP r;
        if (kind == K_EXPR)
          r = step_expr(kid, fs, opened, scope);
        else if (kind == K_WHEN && fs.back().done == D_SELECT &&
                 static_cast<int>(i) < fs.back().num)
          r = step_when(kid, fs, opened);
        else
          r = step_stmt(kid, fs, opened);
        if (!opened) fs.back().vals[i] = r;
        continue;
      }
      SEXP v = f.kind == K_EXPR ? done_expr(f) : done_stmt(f);
      fs.pop_back();
      if (fs.size() == base) return v;
      Frame& p = fs.back();
      p.vals[p.i - 1] = v;
    }
  }

  SEXP walk_stmt(SEXP s) {
    std::vector<Frame> fs;
    bool opened;
    SEXP r = step_stmt(s, fs, opened);
    if (!opened) return r;
    return run(fs, 0);
  }
};

}  // namespace

// an_expr(e, st): the annotated expression
[[cpp11::register]] SEXP an_expr_cpp(SEXP e, SEXP st, SEXP facts) {
  Walker w(st, facts);
  SEXP r = PROTECT(w.walk_expr(e, R_NilValue));
  w.flush();
  UNPROTECT(1);
  return r;
}

// an_stmts(stmts, st): the annotated statements (a list, names kept)
[[cpp11::register]] SEXP an_stmts_cpp(SEXP stmts, SEXP st, SEXP facts) {
  Walker w(st, facts);
  std::vector<SEXP> in = elems(stmts);
  SEXP out = PROTECT(Rf_allocVector(VECSXP, in.size()));
  for (size_t i = 0; i < in.size(); ++i) SET_VECTOR_ELT(out, i, w.walk_stmt(in[i]));
  SEXP nm = is_list(stmts) ? Rf_getAttrib(stmts, R_NamesSymbol) : R_NilValue;
  if (nm != R_NilValue) Rf_setAttrib(out, R_NamesSymbol, nm);
  w.flush();
  UNPROTECT(1);
  return out;
}
