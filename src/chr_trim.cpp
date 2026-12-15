// Trailing blanks of character values: one pass over the vector.
//
// chr_rtrim_cpp(x): the values of the character vector `x` without their
// trailing blanks (0x20), NA kept.  Equal values of an R vector share one
// CHARSXP, so each distinct value is trimmed once: a small open-addressing
// table maps a CHARSXP to its trimmed form.  `x` itself when no value has a
// trailing blank.  NULL when a value has a byte outside ASCII (the caller
// takes the general path, which handles encodings).

#include <cpp11.hpp>
#include <cstdint>
#include <vector>

namespace {

struct trim_memo {
  std::vector<SEXP> key, val;
  size_t mask, used;
  trim_memo() : key(1024, nullptr), val(1024, nullptr), mask(1023), used(0) {}
  static size_t slot_of(SEXP s, size_t mask) {
    uintptr_t h = reinterpret_cast<uintptr_t>(s);
    h ^= h >> 17;
    h *= 0x9E3779B97F4A7C15ULL;
    return static_cast<size_t>(h >> 7) & mask;
  }
  SEXP* find(SEXP s) {
    size_t i = slot_of(s, mask);
    while (key[i] != nullptr) {
      if (key[i] == s) return &val[i];
      i = (i + 1) & mask;
    }
    return nullptr;
  }
  void grow() {
    std::vector<SEXP> ok(key), ov(val);
    size_t n = key.size() * 2;
    key.assign(n, nullptr);
    val.assign(n, nullptr);
    mask = n - 1;
    for (size_t j = 0; j < ok.size(); j++) {
      if (ok[j] == nullptr) continue;
      size_t i = slot_of(ok[j], mask);
      while (key[i] != nullptr) i = (i + 1) & mask;
      key[i] = ok[j];
      val[i] = ov[j];
    }
  }
  void put(SEXP s, SEXP v) {
    if (2 * (used + 1) > key.size()) grow();
    size_t i = slot_of(s, mask);
    while (key[i] != nullptr) i = (i + 1) & mask;
    key[i] = s;
    val[i] = v;
    used++;
  }
};

}  // namespace

[[cpp11::register]]
SEXP chr_rtrim_cpp(SEXP x) {
  R_xlen_t n = Rf_xlength(x);
  trim_memo memo;
  SEXP out = R_NilValue;
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP s = STRING_ELT(x, i);
    if (s == NA_STRING) {
      if (out != R_NilValue) SET_STRING_ELT(out, i, s);
      continue;
    }
    SEXP* hit = memo.find(s);
    SEXP r;
    if (hit != nullptr) {
      r = *hit;
    } else {
      const unsigned char* p = reinterpret_cast<const unsigned char*>(CHAR(s));
      int len = LENGTH(s);
      for (int j = 0; j < len; j++) {
        if (p[j] > 0x7f) {
          if (out != R_NilValue) UNPROTECT(1);
          return R_NilValue;
        }
      }
      int k = len;
      while (k > 0 && p[k - 1] == ' ') k--;
      if (k == len) {
        r = s;
      } else {
        if (out == R_NilValue) {
          // the result vector exists before the first new value is made
          // (a value made first could be collected while it is allocated)
          out = PROTECT(Rf_allocVector(STRSXP, n));
          for (R_xlen_t j = 0; j < i; j++) SET_STRING_ELT(out, j, STRING_ELT(x, j));
        }
        r = Rf_mkCharLenCE(reinterpret_cast<const char*>(p), k, CE_NATIVE);
        // (kept alive by `out`: it is set below before anything else is made)
      }
      memo.put(s, r);
    }
    if (out != R_NilValue) {
      SET_STRING_ELT(out, i, r);
    } else if (r != s) {
      out = PROTECT(Rf_allocVector(STRSXP, n));
      for (R_xlen_t j = 0; j < i; j++) SET_STRING_ELT(out, j, STRING_ELT(x, j));
      SET_STRING_ELT(out, i, r);
    }
  }
  if (out == R_NilValue) return x;
  UNPROTECT(1);
  return out;
}
