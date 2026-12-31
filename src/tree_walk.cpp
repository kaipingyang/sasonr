// Walks over nested R values that the translator makes once per step, done
// in one pass in C++ instead of one R call per node.
//
// list_field_values_cpp(x, field): the `field` element (`y[[field]]`, exact
// name, first match) of `x` and of every list nested in it, for the lists
// that have one, in no particular order (list_field_values() of sasonr.lang
// without the NULLs of the lists that have none). NULL when the value holds
// a pairlist: the caller takes the R walk.
//
// lang_strings_cpp(e): the character vectors inside a call, in the order
// as.list() gives the parts of each call (its head first), combined; `e`
// itself when it is one (drop_dead_inits()'s strings() in
// R/codegen_tidy.R). Only calls and pairlists are entered.
//
// tree_has_string_cpp(x, value): whether a character vector inside `x` or
// a list nested in it holds the string `value` (TRUE also when the value
// holds a pairlist: the caller then walks it in R). FALSE means no node of
// `x` can have `value` as a field.

#include <cpp11.hpp>
#include <cstring>
#include <vector>

namespace {

bool ascii(SEXP s) {
  for (const unsigned char* c = reinterpret_cast<const unsigned char*>(CHAR(s)); *c; ++c) {
    if (*c > 127) return false;
  }
  return true;
}

// the element of list `x` named `field` (the first one), or nullptr
SEXP named_elt(SEXP x, SEXP field) {
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  if (names == R_NilValue) return nullptr;
  R_xlen_t n = Rf_xlength(x);
  // (an ASCII field: its bytes are the same in every encoding, and no
  // other string has them)
  const char* f = CHAR(field);
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP s = STRING_ELT(names, i);
    if (s == NA_STRING) continue;
    if (s == field || std::strcmp(CHAR(s), f) == 0) {
      return VECTOR_ELT(x, i);
    }
  }
  return nullptr;
}

void lang_strings(SEXP e, std::vector<SEXP>& out) {
  if (TYPEOF(e) == STRSXP) {
    out.push_back(e);
    return;
  }
  if (TYPEOF(e) != LANGSXP && TYPEOF(e) != LISTSXP) return;
  for (SEXP p = e; p != R_NilValue; p = CDR(p)) {
    lang_strings(CAR(p), out);
  }
}

}  // namespace

[[cpp11::register]]
SEXP list_field_values_cpp(SEXP x, SEXP field) {
  if (TYPEOF(field) != STRSXP || Rf_xlength(field) != 1 ||
      STRING_ELT(field, 0) == NA_STRING) {
    return R_NilValue;
  }
  SEXP f = STRING_ELT(field, 0);
  if (!ascii(f)) return R_NilValue;
  if (TYPEOF(x) == LISTSXP) return R_NilValue;
  if (TYPEOF(x) != VECSXP) return Rf_allocVector(VECSXP, 0);
  std::vector<SEXP> stack{x};
  std::vector<SEXP> found;
  while (!stack.empty()) {
    SEXP y = stack.back();
    stack.pop_back();
    SEXP v = named_elt(y, f);
    if (v != nullptr) found.push_back(v);
    R_xlen_t n = Rf_xlength(y);
    for (R_xlen_t i = 0; i < n; ++i) {
      SEXP k = VECTOR_ELT(y, i);
      if (TYPEOF(k) == VECSXP) {
        stack.push_back(k);
      } else if (TYPEOF(k) == LISTSXP) {
        return R_NilValue;
      }
    }
  }
  SEXP out = PROTECT(Rf_allocVector(VECSXP, found.size()));
  for (size_t i = 0; i < found.size(); ++i) SET_VECTOR_ELT(out, i, found[i]);
  UNPROTECT(1);
  return out;
}

[[cpp11::register]]
SEXP lang_strings_cpp(SEXP e) {
  if (TYPEOF(e) == STRSXP) return e;
  std::vector<SEXP> parts;
  lang_strings(e, parts);
  R_xlen_t n = 0;
  for (SEXP p : parts) n += Rf_xlength(p);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  R_xlen_t k = 0;
  for (SEXP p : parts) {
    R_xlen_t m = Rf_xlength(p);
    for (R_xlen_t i = 0; i < m; ++i) SET_STRING_ELT(out, k++, STRING_ELT(p, i));
  }
  UNPROTECT(1);
  return out;
}

[[cpp11::register]]
bool tree_has_string_cpp(SEXP x, SEXP value) {
  if (TYPEOF(value) != STRSXP || Rf_xlength(value) != 1 ||
      STRING_ELT(value, 0) == NA_STRING || !ascii(STRING_ELT(value, 0))) {
    return true;
  }
  // (an ASCII value: compared byte for byte, whatever the encoding)
  const char* v = CHAR(STRING_ELT(value, 0));
  std::vector<SEXP> stack{x};
  while (!stack.empty()) {
    SEXP y = stack.back();
    stack.pop_back();
    switch (TYPEOF(y)) {
      case STRSXP: {
        R_xlen_t n = Rf_xlength(y);
        for (R_xlen_t i = 0; i < n; ++i) {
          SEXP s = STRING_ELT(y, i);
          if (s != NA_STRING && std::strcmp(CHAR(s), v) == 0) {
            return true;
          }
        }
        break;
      }
      case VECSXP: {
        R_xlen_t n = Rf_xlength(y);
        for (R_xlen_t i = 0; i < n; ++i) stack.push_back(VECTOR_ELT(y, i));
        break;
      }
      case LISTSXP:
        return true;
      default:
        break;
    }
  }
  return false;
}
