// The list AST from the rows of the compiled parsers (parse_expr.cpp,
// parse_stmt.cpp), built in C++.
//
// The rows are those the parsers return (pre-order, `parent` 0 for a root).
// Every row becomes the list node the R parser builds for it: the same
// fields in the same order, the same types, the token span (`span`) and the
// classes. Numeric values are converted in R (as.numeric(), the checks of
// sas_num_literal()) and passed in, so the values are exactly those of the R
// parser; the lengths of LENGTH statements likewise. Strings are the
// token strings themselves (their CHARSXPs), so encodings are kept.
#include <cpp11.hpp>
#include <cstring>
#include <string>
#include <vector>

namespace {

const char* const OPS[] = {"=", "^=", "<",  "<=", ">", ">=", "or",  "and", "||",
                           "+", "-",  "*",  "/",  "**", "min", "max", "not"};
const char* const DO_KINDS[] = {"block", "while", "until", "over", "iter", "list"};

// field names
enum {
  F_NODE, F_VALUE, F_TEXT, F_KIND, F_LINE, F_COL, F_CODE, F_NAME, F_OP, F_ARG, F_LHS,
  F_RHS, F_COLON, F_OPS, F_ARGS, F_ITEMS, F_NEGATE, F_INDEX, F_FROM, F_TO, F_SPAN,
  F_STMT, F_TARGET, F_COND, F_THEN, F_ELSE, F_BODY, F_ARRAY, F_VAR, F_VAR_TEXT, F_BY,
  F_WHILE_UNTIL, F_VALUES, F_EXPR, F_WHENS, F_OTHERWISE, F_HAS_OTHERWISE, F_TARGETS,
  F_VARS, F_DESCENDING, F_SPECS, F_TYPE, F_LEN, F_PREFIX, F_END_LINE, F_END_COL, F_N
};
const char* const FIELDS[] = {
    "node", "value", "text", "kind", "line", "col", "code", "name", "op", "arg", "lhs",
    "rhs", "colon", "ops", "args", "items", "negate", "index", "from", "to", "span",
    "stmt", "target", "cond", "then", "else", "body", "array", "var", "var_text", "by",
    "while_until", "values", "expr", "whens", "otherwise", "has_otherwise", "targets",
    "vars", "descending", "specs", "type", "len", "prefix", "end_line", "end_col"};

// kinds (codes as in R/parse_expr_cpp.R and R/parse_stmt_cpp.R)
enum {
  K_NUM = 0, K_DT, K_STR, K_MISSING, K_VAR, K_UNARY, K_BINARY, K_COMPARE, K_CHAIN, K_IN,
  K_CALL, K_ARRAY, K_OMITTED, K_RANGE,
  K_S_NULL = 20, K_S_ASSIGN, K_S_SUM, K_S_IF, K_S_SUBSET_IF, K_S_DO, K_S_SELECT, K_S_LEAVE,
  K_S_CONTINUE, K_S_DELETE, K_S_STOP, K_S_RETURN, K_S_OUTPUT, K_S_BY, K_S_KEEP, K_S_DROP,
  K_S_LENGTH,
  K_W_WHEN = 40, K_W_WHILE_UNTIL, K_W_TARGET
};
const char* const KIND_NAMES[] = {
    "num", "num", "str", "missing", "var", "unary", "binary", "compare", "chain", "in",
    "call", "array_ref", "omitted", "range"};
const char* const STMT_NAMES[] = {
    "null", "assign", "sum", "if", "subset_if", "do", "select", "leave", "continue",
    "delete", "stop", "return", "output", "by", "keep", "drop", "length"};

// slots (codes as cstmt_slot_names - 1)
enum {
  S_FROM = 12, S_TO = 13, S_BY = 14, S_VALUES = 15, S_WHILE_UNTIL = 16, S_BODY = 17,
  S_EXPR = 18, S_WHENS = 19, S_OTHERWISE = 20
};

SEXP field(SEXP r, const char* nm) {
  SEXP names = Rf_getAttrib(r, R_NamesSymbol);
  R_xlen_t m = Rf_xlength(r);
  for (R_xlen_t i = 0; i < m; ++i) {
    if (std::strcmp(CHAR(STRING_ELT(names, i)), nm) == 0) return VECTOR_ELT(r, i);
  }
  return R_NilValue;
}
const int* ints(SEXP r, const char* nm) {
  SEXP x = field(r, nm);
  return x == R_NilValue ? nullptr : INTEGER(x);
}

struct Builder {
  int n = 0;
  const int *parent, *slot, *kind, *tok, *tok2, *flag, *sgn, *op, *line, *col, *sp1,
      *sp2, *nops, *ops, *npay, *pay, *paylen;
  const double *value, *value_to;
  SEXP ptype, pvalue, plow;
  const int *pline, *pcol;
  SEXP built, fnames, span_names, classes, ops_chr;
  std::vector<int> kid_start, kids, ops_start, pay_start;

  // children of row i (0-based rows) as 0-based row indices
  int nkids(int i) const { return kid_start[i + 1] - kid_start[i]; }
  int kid(int i, int j) const { return kids[kid_start[i] + j]; }
  SEXP node(int row) const { return VECTOR_ELT(built, row); }

  SEXP tok_str(SEXP v, int t) const { return STRING_ELT(v, t - 1); }

  // a list under construction (protected until close()); for a row i with a
  // token span, one more field, `span`, and the classes, as
  // `x$span <- ...; class(x) <- ...` in R
  struct L {
    SEXP x, nm;
    int j, row;
  };
  L open(int m, int row = -1) const {
    L l;
    l.row = row >= 0 && sp1[row] != NA_INTEGER ? row : -1;
    if (l.row >= 0) ++m;
    l.x = PROTECT(Rf_allocVector(VECSXP, m));
    l.nm = PROTECT(Rf_allocVector(STRSXP, m));
    l.j = 0;
    return l;
  }
  void put(L& l, int f, SEXP v) const {
    SET_STRING_ELT(l.nm, l.j, STRING_ELT(fnames, f));
    SET_VECTOR_ELT(l.x, l.j++, v);
  }
  SEXP close(L& l) const {
    int i = l.row;
    if (i >= 0) {
      int b = sp1[i], e = sp2[i];
      SEXP sp = Rf_allocVector(INTSXP, 6);
      put(l, F_SPAN, sp);
      int* s = INTEGER(sp);
      s[0] = b;
      s[1] = e;
      s[2] = pline[b - 1];
      s[3] = pcol[b - 1];
      s[4] = pline[e - 1];
      s[5] = pcol[e - 1];
      Rf_setAttrib(sp, R_NamesSymbol, span_names);
    }
    Rf_setAttrib(l.x, R_NamesSymbol, l.nm);
    if (i >= 0) {
      int k = kind[i];
      SEXP cls = k < 14                ? VECTOR_ELT(classes, k)
                 : (k >= 20 && k < 40) ? VECTOR_ELT(classes, k - 6)
                                       : R_NilValue;
      if (cls != R_NilValue) Rf_setAttrib(l.x, R_ClassSymbol, cls);
    }
    UNPROTECT(2);
    return l.x;
  }

  SEXP sint(int v) const { return Rf_ScalarInteger(v); }
  SEXP sstr(SEXP chr) const { return Rf_ScalarString(chr); }
  SEXP sstr(const std::string& s, cetype_t enc) const {
    SEXP c = PROTECT(Rf_mkCharLenCE(s.data(), (int)s.size(), enc));
    SEXP out = Rf_ScalarString(c);
    UNPROTECT(1);
    return out;
  }
  static cetype_t enc_of(SEXP chr) {
    cetype_t e = Rf_getCharCE(chr);
    return e == CE_UTF8 || e == CE_LATIN1 ? e : CE_NATIVE;
  }
  // paste0(a, ".", b) of two token strings
  SEXP dotted(SEXP a, SEXP b) const {
    std::string s(CHAR(a));
    s += '.';
    s += CHAR(b);
    cetype_t e = enc_of(a);
    if (e == CE_NATIVE) e = enc_of(b);
    return sstr(s, e);
  }
  // a list of the nodes of rows `rows`
  SEXP node_list(const std::vector<int>& rows) const {
    SEXP out = PROTECT(Rf_allocVector(VECSXP, (R_xlen_t)rows.size()));
    for (size_t j = 0; j < rows.size(); ++j) SET_VECTOR_ELT(out, j, node(rows[j]));
    UNPROTECT(1);
    return out;
  }
  std::vector<int> kids_in(int i, int s) const {
    std::vector<int> out;
    for (int j = 0; j < nkids(i); ++j) {
      int k = kid(i, j);
      if (slot[k] == s) out.push_back(k);
    }
    return out;
  }
  std::vector<int> all_kids(int i, int from = 0) const {
    std::vector<int> out;
    for (int j = from; j < nkids(i); ++j) out.push_back(kid(i, j));
    return out;
  }
  // the single child in slot s, or NULL
  SEXP one(int i, int s) const {
    for (int j = 0; j < nkids(i); ++j) {
      int k = kid(i, j);
      if (slot[k] == s) return node(k);
    }
    return R_NilValue;
  }

  // one varlist item (parse_varlist_item()) from its payload code and token
  SEXP varitem(int code, int t) const {
    SEXP nm = tok_str(plow, t);
    L l;
    switch (code) {
      case 0:
        l = open(2);
        put(l, F_KIND, Rf_mkString("array"));
        put(l, F_NAME, sstr(nm));
        break;
      case 1:
        l = open(3);
        put(l, F_KIND, Rf_mkString("pos_range"));
        put(l, F_FROM, sstr(nm));
        put(l, F_TO, sstr(tok_str(plow, t + 3)));
        break;
      case 2:
        l = open(4);
        put(l, F_KIND, Rf_mkString("range"));
        put(l, F_FROM, sstr(nm));
        put(l, F_TO, sstr(tok_str(plow, t + 2)));
        put(l, F_TEXT, sstr(tok_str(pvalue, t)));
        break;
      case 3:
        l = open(2);
        put(l, F_KIND, Rf_mkString("prefix"));
        put(l, F_PREFIX, sstr(nm));
        break;
      case 4:
        l = open(2);
        put(l, F_KIND, Rf_mkString("special"));
        put(l, F_NAME, sstr(nm));
        break;
      default:
        l = open(3);
        put(l, F_KIND, Rf_mkString("name"));
        put(l, F_NAME, sstr(nm));
        put(l, F_TEXT, sstr(tok_str(pvalue, t)));
    }
    return close(l);
  }
  SEXP items(int i) const {
    int m = npay[i] / 2;
    SEXP out = PROTECT(Rf_allocVector(VECSXP, m));
    int b = pay_start[i];
    for (int j = 0; j < m; ++j) {
      SET_VECTOR_ELT(out, j, varitem(pay[b + 2 * j], pay[b + 2 * j + 1]));
    }
    UNPROTECT(1);
    return out;
  }
  // the specs of a LENGTH statement (parse_length()); the lengths come from
  // R (paylen, one per payload pair), checked there
  SEXP length_specs(int i) const {
    int m = npay[i] / 2;
    int b = pay_start[i];
    SEXP specs = PROTECT(Rf_allocVector(VECSXP, m));
    SEXP cur = PROTECT(Rf_allocVector(VECSXP, m));
    int ns = 0, nc = 0;
    for (int j = 0; j < m; ++j) {
      int code = pay[b + 2 * j], t = pay[b + 2 * j + 1];
      if (code < 10) {
        SET_VECTOR_ELT(cur, nc++, varitem(code, t));
        continue;
      }
      SEXP vars = PROTECT(Rf_allocVector(VECSXP, nc));
      for (int q = 0; q < nc; ++q) SET_VECTOR_ELT(vars, q, VECTOR_ELT(cur, q));
      L l = open(3);
      put(l, F_VARS, vars);
      put(l, F_TYPE, Rf_mkString(code == 10 ? "char" : "num"));
      put(l, F_LEN, sint(paylen[(b / 2) + j]));
      SET_VECTOR_ELT(specs, ns++, close(l));
      UNPROTECT(1);
      nc = 0;
    }
    SEXP out = PROTECT(Rf_allocVector(VECSXP, ns));
    for (int q = 0; q < ns; ++q) SET_VECTOR_ELT(out, q, VECTOR_ELT(specs, q));
    UNPROTECT(3);
    return out;
  }

  SEXP expr_node(int i) const {
    int k = kind[i];
    int ln = line[i];
    bool has_col = col[i] != NA_INTEGER;
    L l;
    switch (k) {
      case K_NUM:
      case K_DT: {
        SEXP v = tok_str(pvalue, tok[i]);
        l = open(has_col ? 6 : 5, i);
        put(l, F_NODE, Rf_mkString("num"));
        put(l, F_VALUE, Rf_ScalarReal(value[i]));
        if (k == K_NUM && !has_col && sgn[i] < 0) {
          put(l, F_TEXT, sstr(std::string("-") + CHAR(v), enc_of(v)));
        } else {
          put(l, F_TEXT, sstr(v));
        }
        put(l, F_KIND, k == K_NUM ? Rf_mkString("num") : sstr(tok_str(ptype, tok[i])));
        put(l, F_LINE, sint(ln));
        if (has_col) put(l, F_COL, sint(col[i]));
        break;
      }
      case K_STR:
        l = open(has_col ? 4 : 3, i);
        put(l, F_NODE, Rf_mkString("str"));
        put(l, F_VALUE, sstr(tok_str(pvalue, tok[i])));
        put(l, F_LINE, sint(ln));
        if (has_col) put(l, F_COL, sint(col[i]));
        break;
      case K_MISSING: {
        l = open(has_col ? 4 : 3, i);
        put(l, F_NODE, Rf_mkString("missing"));
        SEXP v = tok_str(pvalue, tok[i]);
        if (flag[i] == 0) {
          put(l, F_CODE, sstr(v));
        } else if (flag[i] == 1) {
          put(l, F_CODE, Rf_mkString("."));
        } else {
          std::string s(".");
          for (const char* c = CHAR(v); *c; ++c) {
            s += (*c >= 'a' && *c <= 'z') ? (char)(*c - 'a' + 'A') : *c;
          }
          put(l, F_CODE, sstr(s, enc_of(v)));
        }
        put(l, F_LINE, sint(ln));
        if (has_col) put(l, F_COL, sint(col[i]));
        break;
      }
      case K_VAR:
        if (flag[i] == 1) {
          l = open(4, i);
          put(l, F_NODE, Rf_mkString("var"));
          SEXP nm = PROTECT(dotted(tok_str(plow, tok[i]), tok_str(plow, tok[i] + 2)));
          put(l, F_NAME, nm);
          put(l, F_TEXT, nm);
          UNPROTECT(1);
          put(l, F_LINE, sint(ln));
        } else {
          l = open(5, i);
          put(l, F_NODE, Rf_mkString("var"));
          put(l, F_NAME, sstr(tok_str(plow, tok[i])));
          put(l, F_TEXT, sstr(tok_str(pvalue, tok[i])));
          put(l, F_LINE, sint(ln));
          put(l, F_COL, sint(col[i]));
        }
        break;
      case K_UNARY:
        l = open(flag[i] == 1 ? 4 : 5, i);
        put(l, F_NODE, Rf_mkString("unary"));
        put(l, F_OP, sstr(STRING_ELT(ops_chr, op[i])));
        put(l, F_ARG, node(kid(i, 0)));
        put(l, F_LINE, sint(ln));
        if (flag[i] != 1) put(l, F_COL, sint(col[i]));
        break;
      case K_BINARY:
        l = open(6, i);
        put(l, F_NODE, Rf_mkString("binary"));
        put(l, F_OP, sstr(STRING_ELT(ops_chr, op[i])));
        put(l, F_LHS, node(kid(i, 0)));
        put(l, F_RHS, node(kid(i, 1)));
        put(l, F_LINE, sint(ln));
        put(l, F_COL, sint(col[i]));
        break;
      case K_COMPARE:
        l = open(6, i);
        put(l, F_NODE, Rf_mkString("compare"));
        put(l, F_OP, sstr(STRING_ELT(ops_chr, op[i])));
        put(l, F_COLON, Rf_ScalarLogical(flag[i] == 1));
        put(l, F_LHS, node(kid(i, 0)));
        put(l, F_RHS, node(kid(i, 1)));
        put(l, F_LINE, sint(ln));
        break;
      case K_CHAIN: {
        l = open(4, i);
        put(l, F_NODE, Rf_mkString("chain"));
        int m = nops[i], b = ops_start[i];
        SEXP o = PROTECT(Rf_allocVector(STRSXP, m));
        for (int j = 0; j < m; ++j) {
          int oc = ops[b + j];
          std::string s(OPS[oc / 2]);
          if (oc % 2 == 1) s += ':';
          SET_STRING_ELT(o, j, Rf_mkChar(s.c_str()));
        }
        put(l, F_OPS, o);
        UNPROTECT(1);
        put(l, F_ARGS, node_list(all_kids(i)));
        put(l, F_LINE, sint(ln));
        break;
      }
      case K_IN:
        l = open(5, i);
        put(l, F_NODE, Rf_mkString("in"));
        put(l, F_LHS, node(kid(i, 0)));
        put(l, F_ITEMS, node_list(all_kids(i, 1)));
        put(l, F_NEGATE, Rf_ScalarLogical(flag[i] == 1));
        put(l, F_LINE, sint(ln));
        break;
      case K_CALL:
        l = open(5, i);
        put(l, F_NODE, Rf_mkString("call"));
        put(l, F_NAME, sstr(tok_str(plow, tok[i])));
        put(l, F_ARGS, node_list(all_kids(i)));
        put(l, F_LINE, sint(ln));
        put(l, F_COL, sint(col[i]));
        break;
      case K_ARRAY:
        l = open(4, i);
        put(l, F_NODE, Rf_mkString("array_ref"));
        put(l, F_NAME, sstr(tok_str(plow, tok[i])));
        put(l, F_INDEX, node_list(all_kids(i)));
        put(l, F_LINE, sint(ln));
        break;
      case K_OMITTED:
        l = open(2, i);
        put(l, F_NODE, Rf_mkString("omitted"));
        put(l, F_LINE, sint(ln));
        break;
      case K_RANGE:
        l = open(3, i);
        put(l, F_NODE, Rf_mkString("range"));
        put(l, F_FROM, Rf_ScalarReal(value[i]));
        put(l, F_TO, Rf_ScalarReal(value_to[i]));
        break;
      default:
        Rf_error("parse_build: unknown expression kind %d", k);
    }
    return close(l);
  }

  SEXP stmt_node(int i) const {
    int k = kind[i];
    SEXP ln = PROTECT(sint(line[i]));
    L l;
    switch (k) {
      case K_S_NULL:
      case K_S_LEAVE:
      case K_S_CONTINUE:
      case K_S_DELETE:
      case K_S_STOP:
      case K_S_RETURN:
        l = open(2, i);
        put(l, F_STMT, Rf_mkString(STMT_NAMES[k - 20]));
        put(l, F_LINE, ln);
        break;
      case K_S_ASSIGN:
        l = open(4, i);
        put(l, F_STMT, Rf_mkString(STMT_NAMES[k - 20]));
        put(l, F_TARGET, node(kid(i, 0)));
        put(l, F_VALUE, node(kid(i, 1)));
        put(l, F_LINE, ln);
        break;
      case K_S_SUM: {
        bool has_col = col[i] != NA_INTEGER;
        l = open(has_col ? 5 : 4, i);
        put(l, F_STMT, Rf_mkString(STMT_NAMES[k - 20]));
        put(l, F_TARGET, node(kid(i, 0)));
        put(l, F_VALUE, node(kid(i, 1)));
        put(l, F_LINE, ln);
        if (has_col) put(l, F_COL, sint(col[i]));
        break;
      }
      case K_S_IF:
        l = open(5, i);
        put(l, F_STMT, Rf_mkString("if"));
        put(l, F_COND, node(kid(i, 0)));
        put(l, F_THEN, node(kid(i, 1)));
        put(l, F_ELSE, nkids(i) > 2 ? node(kid(i, 2)) : R_NilValue);
        put(l, F_LINE, ln);
        break;
      case K_S_SUBSET_IF:
        l = open(3, i);
        put(l, F_STMT, Rf_mkString("subset_if"));
        put(l, F_COND, node(kid(i, 0)));
        put(l, F_LINE, ln);
        break;
      case K_S_DO: {
        int dk = flag[i];
        SEXP body = PROTECT(node_list(kids_in(i, S_BODY)));
        switch (dk) {
          case 0:
            l = open(4, i);
            put(l, F_STMT, Rf_mkString("do"));
            put(l, F_KIND, Rf_mkString("block"));
            put(l, F_BODY, body);
            put(l, F_LINE, ln);
            break;
          case 1:
          case 2:
            l = open(5, i);
            put(l, F_STMT, Rf_mkString("do"));
            put(l, F_KIND, Rf_mkString(DO_KINDS[dk]));
            put(l, F_COND, node(kid(i, 0)));
            put(l, F_BODY, body);
            put(l, F_LINE, ln);
            break;
          case 3:
            l = open(5, i);
            put(l, F_STMT, Rf_mkString("do"));
            put(l, F_KIND, Rf_mkString("over"));
            put(l, F_ARRAY, sstr(tok_str(plow, tok[i])));
            put(l, F_BODY, body);
            put(l, F_LINE, ln);
            break;
          case 4:
            l = open(10, i);
            put(l, F_STMT, Rf_mkString("do"));
            put(l, F_KIND, Rf_mkString("iter"));
            put(l, F_VAR, sstr(tok_str(plow, tok[i])));
            put(l, F_VAR_TEXT, sstr(tok_str(pvalue, tok[i])));
            put(l, F_FROM, one(i, S_FROM));
            put(l, F_TO, one(i, S_TO));
            put(l, F_BY, one(i, S_BY));
            put(l, F_WHILE_UNTIL, one(i, S_WHILE_UNTIL));
            put(l, F_BODY, body);
            put(l, F_LINE, ln);
            break;
          default:
            l = open(7, i);
            put(l, F_STMT, Rf_mkString("do"));
            put(l, F_KIND, Rf_mkString("list"));
            put(l, F_VAR, sstr(tok_str(plow, tok[i])));
            put(l, F_VAR_TEXT, sstr(tok_str(pvalue, tok[i])));
            put(l, F_VALUES, node_list(kids_in(i, S_VALUES)));
            put(l, F_BODY, body);
            put(l, F_LINE, ln);
        }
        SEXP out = close(l);
        UNPROTECT(2);
        return out;
      }
      case K_S_SELECT:
        l = open(8, i);
        put(l, F_STMT, Rf_mkString("select"));
        put(l, F_EXPR, one(i, S_EXPR));
        put(l, F_WHENS, node_list(kids_in(i, S_WHENS)));
        put(l, F_OTHERWISE, one(i, S_OTHERWISE));
        put(l, F_HAS_OTHERWISE, Rf_ScalarLogical(flag[i] == 1));
        put(l, F_LINE, ln);
        put(l, F_END_LINE, sint(pline[tok[i] - 1]));
        put(l, F_END_COL, sint(pcol[tok[i] - 1]));
        break;
      case K_S_OUTPUT: {
        l = open(3, i);
        put(l, F_STMT, Rf_mkString("output"));
        int a = tok[i], b = tok2[i];
        int m = b >= a ? b - a + 1 : 0;
        SEXP t = PROTECT(Rf_allocVector(STRSXP, m));
        for (int j = 0; j < m; ++j) SET_STRING_ELT(t, j, tok_str(plow, a + j));
        put(l, F_TARGETS, t);
        UNPROTECT(1);
        put(l, F_LINE, ln);
        break;
      }
      case K_S_BY: {
        l = open(4, i);
        put(l, F_STMT, Rf_mkString("by"));
        int a = tok[i], b = tok2[i];
        std::vector<int> keep;
        std::vector<int> desc;
        bool prev = false;
        for (int t = a; t <= b; ++t) {
          bool d = std::strcmp(CHAR(tok_str(plow, t)), "descending") == 0;
          if (!d) {
            keep.push_back(t);
            desc.push_back(prev);
          }
          prev = d;
        }
        SEXP v = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)keep.size()));
        SEXP dv = PROTECT(Rf_allocVector(LGLSXP, (R_xlen_t)keep.size()));
        for (size_t j = 0; j < keep.size(); ++j) {
          SET_STRING_ELT(v, j, tok_str(plow, keep[j]));
          LOGICAL(dv)[j] = desc[j];
        }
        put(l, F_VARS, v);
        put(l, F_DESCENDING, dv);
        UNPROTECT(2);
        put(l, F_LINE, ln);
        break;
      }
      case K_S_KEEP:
      case K_S_DROP:
        l = open(3, i);
        put(l, F_STMT, Rf_mkString(STMT_NAMES[k - 20]));
        put(l, F_ITEMS, items(i));
        put(l, F_LINE, ln);
        break;
      case K_S_LENGTH:
        l = open(3, i);
        put(l, F_STMT, Rf_mkString("length"));
        put(l, F_SPECS, length_specs(i));
        put(l, F_LINE, ln);
        break;
      case K_W_WHEN: {
        l = open(3, i);
        put(l, F_VALUES, node_list(kids_in(i, S_VALUES)));
        std::vector<int> b = kids_in(i, S_BODY);
        put(l, F_BODY, node(b.at(0)));
        put(l, F_LINE, ln);
        break;
      }
      case K_W_WHILE_UNTIL:
        l = open(2, i);
        put(l, F_KIND, sstr(tok_str(plow, tok[i])));
        put(l, F_COND, node(kid(i, 0)));
        break;
      case K_W_TARGET:
        l = open(4, i);
        put(l, F_NODE, Rf_mkString("var"));
        put(l, F_NAME, sstr(tok_str(plow, tok[i])));
        put(l, F_TEXT, sstr(tok_str(pvalue, tok[i])));
        put(l, F_LINE, ln);
        break;
      default:
        UNPROTECT(1);
        Rf_error("parse_build: unknown statement kind %d", k);
    }
    SEXP out = close(l);
    UNPROTECT(1);
    return out;
  }

};

}  // namespace

// The list nodes of rows 1..n of `r` (the result of parse_expr_cpp() or
// parse_stmt_cpp()), a list of n nodes (the statement and expression nodes
// the R parser builds; wrapper rows give their payload lists). `value`: the
// numeric value of every num row (sign applied), `value_to`: the upper bound
// of every range row; `paylen`: per payload pair, the length of a LENGTH
// spec (NA elsewhere); `ptype`, `pvalue`, `plow`, `pline`, `pcol`: the
// parser's token columns (p$type, p$value, p$low, p$line, p$col).
[[cpp11::register]]
SEXP cparse_build_cpp(SEXP r, SEXP value, SEXP value_to, SEXP paylen, int n, SEXP ptype,
                      SEXP pvalue, SEXP plow, SEXP pline, SEXP pcol) {
  Builder b;
  b.n = n;
  b.parent = ints(r, "parent");
  b.slot = ints(r, "slot");
  b.kind = ints(r, "kind");
  b.tok = ints(r, "tok");
  b.tok2 = ints(r, "tok2");
  b.flag = ints(r, "flag");
  b.sgn = ints(r, "sgn");
  b.op = ints(r, "op");
  b.line = ints(r, "line");
  b.col = ints(r, "col");
  b.sp1 = ints(r, "sp1");
  b.sp2 = ints(r, "sp2");
  b.nops = ints(r, "nops");
  b.ops = ints(r, "ops");
  b.npay = ints(r, "npay");
  b.pay = ints(r, "pay");
  b.paylen = Rf_isNull(paylen) ? nullptr : INTEGER(paylen);
  b.value = REAL(value);
  b.value_to = REAL(value_to);
  b.ptype = ptype;
  b.pvalue = pvalue;
  b.plow = plow;
  b.pline = INTEGER(pline);
  b.pcol = INTEGER(pcol);

  // children (CSR over 0-based rows), chain operators, payload offsets
  b.kid_start.assign(n + 1, 0);
  for (int i = 0; i < n; ++i) {
    if (b.parent[i] > 0) b.kid_start[b.parent[i]]++;
  }
  for (int i = 0; i < n; ++i) b.kid_start[i + 1] += b.kid_start[i];
  b.kids.assign(b.kid_start[n], 0);
  {
    std::vector<int> fill(b.kid_start.begin(), b.kid_start.end() - 1);
    for (int i = 0; i < n; ++i) {
      if (b.parent[i] > 0) b.kids[fill[b.parent[i] - 1]++] = i;
    }
  }
  b.ops_start.assign(n, 0);
  for (int i = 1; i < n; ++i) b.ops_start[i] = b.ops_start[i - 1] + b.nops[i - 1];
  if (b.npay) {
    b.pay_start.assign(n, 0);
    for (int i = 1; i < n; ++i) b.pay_start[i] = b.pay_start[i - 1] + b.npay[i - 1];
  }

  SEXP out;
  cpp11::unwind_protect([&] {
    int nprot = 0;
    b.built = PROTECT(Rf_allocVector(VECSXP, n));
    b.fnames = PROTECT(Rf_allocVector(STRSXP, F_N));
    for (int f = 0; f < F_N; ++f) SET_STRING_ELT(b.fnames, f, Rf_mkChar(FIELDS[f]));
    b.span_names = PROTECT(Rf_allocVector(STRSXP, 6));
    const char* sn[] = {"tok", "tok_end", "line", "col", "end_line", "end_col"};
    for (int j = 0; j < 6; ++j) SET_STRING_ELT(b.span_names, j, Rf_mkChar(sn[j]));
    b.ops_chr = PROTECT(Rf_allocVector(STRSXP, 17));
    for (int j = 0; j < 17; ++j) SET_STRING_ELT(b.ops_chr, j, Rf_mkChar(OPS[j]));
    // classes: expression kinds 0..13, statement kinds 20..36 at 14..30
    b.classes = PROTECT(Rf_allocVector(VECSXP, 31));
    for (int k = 0; k < 31; ++k) {
      bool ex = k < 14;
      std::string c = ex ? std::string("sas_") + KIND_NAMES[k]
                         : std::string("sas_stmt_") + STMT_NAMES[k - 14];
      SEXP cv = Rf_allocVector(STRSXP, 2);
      SET_VECTOR_ELT(b.classes, k, cv);
      SET_STRING_ELT(cv, 0, Rf_mkChar(c.c_str()));
      SET_STRING_ELT(cv, 1, Rf_mkChar(ex ? "sas_node" : "sas_stmt"));
    }
    nprot = 5;
    for (int i = n - 1; i >= 0; --i) {
      SEXP x = b.kind[i] >= 20 ? b.stmt_node(i) : b.expr_node(i);
      SET_VECTOR_ELT(b.built, i, x);
    }
    out = b.built;
    UNPROTECT(nprot);
  });
  return out;
}
