// An uncompressed .sas7bdat file written from column vectors.
//
// sas7bdat_write_cpp(cols, names, widths, formats, informats, labels, path,
// created): writes the data frame given as a list of plain double and
// character vectors through the vendored ReadStat sas7bdat writer
// (src/readstat, MIT). The file layout (header, subheaders, pages) is
// ReadStat's; the rows are filled in place, page by page, straight from the
// column vectors (readstat_sas7bdat_write_rows_inplace()), with the values
// encoded as ReadStat's per-value insert calls encode them:
//
// * numeric: the 8 bytes of a finite value; a value that is not finite is a
//   missing value: the tag in byte 4 (little endian; the tagged NA of
//   haven), lower case letters upper-cased, none for the ordinary missing
//   value (NA, NaN, Inf); a tag outside A-Z and _ is an error;
// * character: the UTF-8 bytes without trailing blanks, padded with blanks
//   to the width; NA is all blanks.
//
// `widths` is the width of each variable (8 for numeric ones). A character
// value longer than its width (after its trailing blanks) makes the writer
// start again with the widths widened to the longest value of each column,
// with a warning per widened column; the file is then rewritten.
// `formats`, `informats`, `labels`: one string per variable, NA for none.
// `created`: the file timestamp (seconds since 1970), NA for the current
// time. `utf8_session`: whether the native encoding is UTF-8.
//
// A value that is not valid UTF-8 or cannot be translated to UTF-8 fails
// (an error naming the row and the variable): nothing is written as raw
// bytes.

#include <cpp11.hpp>

#include <cstdio>
#include <cstring>
#include <string>
#include <vector>

#include "readstat/readstat.h"
#include "readstat/sas/readstat_sas7bdat_inplace.h"

namespace {

enum fill_status {
  FILL_OK = 0,
  FILL_TOO_LONG = 2,
  FILL_BAD_TAG = 3,
  FILL_BAD_STRING = 4
};

// whether the session's native encoding is UTF-8 (set by each call)
bool native_utf8 = true;

#ifdef WORDS_BIGENDIAN
const int TAG_BYTE = 3;
#else
const int TAG_BYTE = 4;
#endif

bool little_endian() {
  const uint16_t one = 1;
  unsigned char c;
  std::memcpy(&c, &one, 1);
  return c == 1;
}

// The stored form of a missing value with tag code `code` (0 for ._, 1 for
// ., 2-27 for .A-.Z), as sas7bdat_write_missing_tagged_raw() stores it.
void missing_bytes(unsigned char code, unsigned char* out) {
  std::memset(out, 0, 8);
  unsigned char stored = static_cast<unsigned char>(~code);
  if (little_endian()) {
    out[5] = stored;
    out[6] = 0xFF;
    out[7] = 0xFF;
  } else {
    out[0] = 0xFF;
    out[1] = 0xFF;
    out[2] = stored;
  }
}

struct fill_ctx {
  readstat_writer_t* writer;
  int ncol;
  std::vector<SEXP> cols;
  std::vector<bool> is_chr;
  std::vector<size_t> off;
  std::vector<size_t> width;
  unsigned char miss[28][8];
  // the failing cell (row-major first) of FILL_BAD_TAG or FILL_TOO_LONG
  int64_t err_row;
  int err_col;
  char err_tag;
};

// The tag code of a non-finite value: 1 for the ordinary missing value, 0
// for ._, 2-27 for .A-.Z; -1 for a tag outside A-Z and _ (`tag` set).
int tag_code(double v, char* tag) {
  unsigned char b[8];
  std::memcpy(b, &v, 8);
  char t = static_cast<char>(b[TAG_BYTE]);
  if (t == '\0') return 1;
  if (t >= 'a' && t <= 'z') t = static_cast<char>(t - ('a' - 'A'));
  *tag = t;
  if (t == '_') return 0;
  if (t >= 'A' && t <= 'Z') return t - 'A' + 2;
  return -1;
}

inline bool all_ascii(const char* p, size_t n) {
  for (size_t i = 0; i < n; i++) {
    if (static_cast<unsigned char>(p[i]) > 0x7F) return false;
  }
  return true;
}

// Whether `p` is well-formed UTF-8 (no overlong forms, surrogates or code
// points above U+10FFFF).
bool valid_utf8(const unsigned char* p, size_t n) {
  size_t i = 0;
  while (i < n) {
    unsigned char c = p[i];
    if (c < 0x80) {
      i++;
      continue;
    }
    size_t k;
    unsigned int cp;
    if (c >= 0xC2 && c <= 0xDF) {
      k = 1;
      cp = c & 0x1F;
    } else if (c >= 0xE0 && c <= 0xEF) {
      k = 2;
      cp = c & 0x0F;
    } else if (c >= 0xF0 && c <= 0xF4) {
      k = 3;
      cp = c & 0x07;
    } else {
      return false;
    }
    if (i + k >= n) return false;
    for (size_t m = 1; m <= k; m++) {
      unsigned char cc = p[i + m];
      if ((cc & 0xC0) != 0x80) return false;
      cp = (cp << 6) | (cc & 0x3F);
    }
    if ((k == 2 && cp < 0x800) || (k == 3 && cp < 0x10000) || cp > 0x10FFFF ||
        (cp >= 0xD800 && cp <= 0xDFFF)) {
      return false;
    }
    i += k + 1;
  }
  return true;
}

struct translation {
  SEXP s;
  const char* out;
};

SEXP translate_body(void* data) {
  translation* t = static_cast<translation*>(data);
  t->out = Rf_translateCharUTF8(t->s);
  return R_NilValue;
}

SEXP translate_failed(SEXP, void* data) {
  static_cast<translation*>(data)->out = NULL;
  return R_NilValue;
}

// The UTF-8 bytes of a non-missing string and their length without the
// trailing blanks; NULL for a value that is not valid UTF-8 or cannot be
// translated to UTF-8 (the write fails). ASCII values, values marked UTF-8
// and native values in a UTF-8 session are used as they are; others are
// translated as haven translates them (Rf_translateCharUTF8()).
inline const char* utf8_trimmed(SEXP s, size_t* len) {
  const char* p = CHAR(s);
  size_t n = static_cast<size_t>(LENGTH(s));
  if (!all_ascii(p, n)) {
    cetype_t ce = Rf_getCharCE(s);
    if (ce == CE_BYTES) return NULL;
    if (ce != CE_UTF8 && !(ce == CE_NATIVE && native_utf8)) {
      translation t = {s, NULL};
      R_tryCatchError(translate_body, &t, translate_failed, &t);
      if (t.out == NULL) return NULL;
      p = t.out;
      n = std::strlen(p);
    }
    if (!valid_utf8(reinterpret_cast<const unsigned char*>(p), n)) return NULL;
  }
  while (n > 0 && p[n - 1] == ' ') n--;
  *len = n;
  return p;
}

int fill_rows(void* user, char* dest, size_t row_length, int64_t first,
              int64_t nrows) {
  fill_ctx* ctx = static_cast<fill_ctx*>(user);
  int status = FILL_OK;
  for (int j = 0; j < ctx->ncol; j++) {
    char* d = dest + ctx->off[j];
    SEXP col = ctx->cols[j];
    if (ctx->is_chr[j]) {
      size_t w = ctx->width[j];
      const SEXP* x = STRING_PTR_RO(col) + first;
      void* vmax = vmaxget();
      // (runs of equal values share one CHARSXP: its bytes are looked at
      // once per run)
      SEXP prev = NULL;
      const char* p = NULL;
      size_t n = 0;
      for (int64_t r = 0; r < nrows; r++, d += row_length) {
        SEXP s = x[r];
        if (s == NA_STRING) {
          std::memset(d, ' ', w);
          continue;
        }
        if (s != prev) {
          vmaxset(vmax);
          p = utf8_trimmed(s, &n);
          prev = s;
          if (p == NULL) {
            status = FILL_BAD_STRING;
            break;
          }
          if (n > w) {
            status = FILL_TOO_LONG;
            break;
          }
        }
        std::memcpy(d, p, n);
        std::memset(d + n, ' ', w - n);
      }
      vmaxset(vmax);
    } else {
      const double* x = REAL_RO(col) + first;
      for (int64_t r = 0; r < nrows; r++, d += row_length) {
        double v = x[r];
        if (R_finite(v)) {
          std::memcpy(d, &v, 8);
          continue;
        }
        char tag = 0;
        int code = tag_code(v, &tag);
        if (code < 0) {
          status = FILL_BAD_TAG;
          break;
        }
        std::memcpy(d, ctx->miss[code], 8);
      }
    }
    if (status != FILL_OK) break;
  }
  if (status == FILL_OK) return FILL_OK;
  // the failing cell: the first value that is not valid UTF-8 (the old
  // path failed on it before writing); else the first value longer than its
  // width (the columns are widened first); else the first bad tag, in row
  // order, as a row-by-row writer meets it
  int64_t row[5] = {-1, -1, -1, -1, -1};
  int col[5] = {-1, -1, -1, -1, -1};
  char bad_tag = 0;
  for (int64_t r = 0; r < nrows; r++) {
    for (int j = 0; j < ctx->ncol; j++) {
      SEXP col_j = ctx->cols[j];
      int st = FILL_OK;
      if (ctx->is_chr[j]) {
        SEXP s = STRING_ELT(col_j, first + r);
        if (s == NA_STRING) continue;
        size_t n = 0;
        void* vmax = vmaxget();
        const char* p = utf8_trimmed(s, &n);
        vmaxset(vmax);
        if (p == NULL) {
          st = FILL_BAD_STRING;
        } else if (n > ctx->width[j]) {
          st = FILL_TOO_LONG;
        }
      } else {
        double v = REAL_ELT(col_j, first + r);
        char tag = 0;
        if (!R_finite(v) && tag_code(v, &tag) < 0) {
          st = FILL_BAD_TAG;
          if (row[st] < 0) bad_tag = tag;
        }
      }
      if (st != FILL_OK && row[st] < 0) {
        row[st] = first + r;
        col[st] = j;
      }
    }
  }
  const int order[3] = {FILL_BAD_STRING, FILL_TOO_LONG, FILL_BAD_TAG};
  for (int k = 0; k < 3; k++) {
    int st = order[k];
    if (row[st] >= 0) {
      ctx->err_row = row[st];
      ctx->err_col = col[st];
      ctx->err_tag = bad_tag;
      return st;
    }
  }
  return status;
}

ssize_t data_writer(const void* data, size_t len, void* ctx) {
  return fwrite(data, sizeof(char), len, static_cast<FILE*>(ctx));
}

struct file_writer {
  readstat_writer_t* writer;
  FILE* out;
  file_writer() : writer(readstat_writer_init()), out(NULL) {}
  ~file_writer() {
    if (out != NULL) fclose(out);
    readstat_writer_free(writer);
  }
};

const char* opt_string(SEXP x, int i) {
  SEXP s = STRING_ELT(x, i);
  return s == NA_STRING ? NULL : Rf_translateCharUTF8(s);
}

[[noreturn]] void bad_string(cpp11::strings names, int j, int64_t i) {
  cpp11::stop("the value in row %d of %s is not valid UTF-8",
              static_cast<int>(i + 1), Rf_translateCharUTF8(STRING_ELT(names, j)));
}

// One attempt with the widths `width`; FILL_TOO_LONG when a value does not
// fit (the file is then incomplete and is written again).
int write_once(cpp11::list cols, cpp11::strings names,
               const std::vector<int>& width, cpp11::strings formats,
               cpp11::strings informats, cpp11::strings labels,
               const std::string& path, double created) {
  file_writer fw;
  fw.out = fopen(path.c_str(), "wb");
  if (fw.out == NULL) {
    cpp11::stop("Failed to open '%s' for writing", path.c_str());
  }
  readstat_writer_t* w = fw.writer;
  readstat_error_t status;
  if ((status = readstat_set_data_writer(w, data_writer)) != READSTAT_OK) {
    cpp11::stop("Writing failure: %s.", readstat_error_message(status));
  }
  if (R_finite(created)) {
    readstat_writer_set_file_timestamp(w, static_cast<time_t>(created));
  }
  readstat_writer_set_compression(w, READSTAT_COMPRESS_NONE);

  int p = cols.size();
  long n = Rf_xlength(cols[0]);
  if ((status = readstat_begin_writing_sas7bdat(w, fw.out, n)) != READSTAT_OK) {
    cpp11::stop("Failed to create file: %s.", readstat_error_message(status));
  }
  if ((status = readstat_validate_metadata(w)) != READSTAT_OK) {
    cpp11::stop("Failed to write metadata: %s.", readstat_error_message(status));
  }

  fill_ctx ctx;
  ctx.writer = w;
  ctx.ncol = p;
  ctx.cols.resize(p);
  ctx.is_chr.resize(p);
  ctx.off.resize(p);
  ctx.width.resize(p);
  ctx.err_row = -1;
  ctx.err_col = -1;
  ctx.err_tag = 0;
  for (int c = 0; c < 28; c++) missing_bytes(static_cast<unsigned char>(c), ctx.miss[c]);

  for (int j = 0; j < p; j++) {
    SEXP col = cols[j];
    bool chr = TYPEOF(col) == STRSXP;
    if (!chr && TYPEOF(col) != REALSXP) {
      cpp11::stop("Columns of type %s not supported yet", Rf_type2char(TYPEOF(col)));
    }
    const char* name = Rf_translateCharUTF8(STRING_ELT(names, j));
    readstat_variable_t* var = readstat_add_variable(
        w, name, chr ? READSTAT_TYPE_STRING : READSTAT_TYPE_DOUBLE, width[j]);
    readstat_variable_set_format(var, opt_string(formats, j));
    const char* inf = opt_string(informats, j);
    if (inf != NULL) readstat_variable_set_informat(var, inf);
    readstat_variable_set_label(var, opt_string(labels, j));
    readstat_variable_set_label_set(var, NULL);
    readstat_variable_set_measure(
        var, chr ? READSTAT_MEASURE_NOMINAL : READSTAT_MEASURE_SCALE);
    readstat_variable_set_display_width(var, 0);
    if ((status = readstat_validate_variable(w, var)) != READSTAT_OK) {
      cpp11::stop("Failed to create column `%s`: %s.", name,
                  readstat_error_message(status));
    }
    ctx.cols[j] = col;
    ctx.is_chr[j] = chr;
  }

  int fstatus = 0;
  if (n > 0) {
    // the physical offsets exist once the data part has begun, which the
    // in-place writer does before its first fill: the fill reads them lazily
    struct lazy {
      static int fill(void* user, char* dest, size_t row_length, int64_t first,
                      int64_t nrows) {
        fill_ctx* c = static_cast<fill_ctx*>(user);
        if (first == 0) {
          for (int j = 0; j < c->ncol; j++) {
            c->off[j] = readstat_sas7bdat_phys_offset(c->writer, j);
            c->width[j] =
                readstat_variable_get_storage_width(readstat_get_variable(c->writer, j));
          }
        }
        return fill_rows(user, dest, row_length, first, nrows);
      }
    };
    status = readstat_sas7bdat_write_rows_inplace(w, &lazy::fill, &ctx, &fstatus);
    if (fstatus == FILL_TOO_LONG) {
      return FILL_TOO_LONG;
    }
    if (fstatus == FILL_BAD_STRING) {
      bad_string(names, ctx.err_col, ctx.err_row);
    }
    if (fstatus == FILL_BAD_TAG) {
      cpp11::stop("Failed to insert value [%i, %i]: %s.",
                  static_cast<int>(ctx.err_row + 1), ctx.err_col + 1,
                  readstat_error_message(READSTAT_ERROR_TAGGED_VALUE_IS_OUT_OF_RANGE));
    }
    if (status != READSTAT_OK) {
      cpp11::stop("Writing failure: %s.", readstat_error_message(status));
    }
  }
  if ((status = readstat_end_writing(w)) != READSTAT_OK) {
    cpp11::stop("Writing failure: %s.", readstat_error_message(status));
  }
  return FILL_OK;
}

}  // namespace

[[cpp11::register]]
void sas7bdat_write_cpp(cpp11::list cols, cpp11::strings names,
                        cpp11::integers widths, cpp11::strings formats,
                        cpp11::strings informats, cpp11::strings labels,
                        cpp11::strings path, double created, bool utf8_session) {
  int p = cols.size();
  if (p == 0) return;
  native_utf8 = utf8_session;
  std::string fpath(Rf_translateChar(path[0]));
  std::vector<int> width(widths.begin(), widths.end());
  bool slow = false;
  R_xlen_t nrow = Rf_xlength(cols[0]);
  for (int j = 0; j < p; j++) {
    if (Rf_xlength(cols[j]) != nrow) {
      cpp11::stop("Column %d has %d values, not %d.", j + 1,
                  static_cast<int>(Rf_xlength(cols[j])), static_cast<int>(nrow));
    }
    if (TYPEOF(cols[j]) == STRSXP && width[j] < 1) slow = true;
  }
  if (!slow &&
      write_once(cols, names, width, formats, informats, labels, fpath, created) ==
          FILL_OK) {
    return;
  }
  // a value longer than its width (or no width): the width of each character
  // column is the length of its longest value (at least 1) when that is
  // more than the given width, with a warning when a width was given
  for (int j = 0; j < p; j++) {
    SEXP col = cols[j];
    if (TYPEOF(col) != STRSXP) continue;
    size_t longest = 1;
    R_xlen_t n = Rf_xlength(col);
    for (R_xlen_t i = 0; i < n; i++) {
      SEXP s = STRING_ELT(col, i);
      if (s == NA_STRING) continue;
      size_t len = 0;
      void* vmax = vmaxget();
      if (utf8_trimmed(s, &len) == NULL) bad_string(names, j, i);
      vmaxset(vmax);
      if (len > longest) longest = len;
    }
    if (static_cast<int>(longest) > width[j]) {
      if (width[j] > 0) {
        cpp11::warning(
            "Column `%s` contains string values longer than user width %d. "
            "Width set to %d to accommodate.",
            Rf_translateCharUTF8(STRING_ELT(names, j)), width[j],
            static_cast<int>(longest));
      }
      width[j] = static_cast<int>(longest);
    }
  }
  write_once(cols, names, width, formats, informats, labels, fpath, created);
}
