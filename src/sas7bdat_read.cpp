// The values of an uncompressed .sas7bdat file, read page by page into
// column buffers.
//
// sas7bdat_read_cpp(path, ncol, sel, miss): a list with one vector per
// selected variable (0-based positions `sel`, file order), or NULL when the
// file is not one this reader handles; the caller then takes the general
// path, which reads (or rejects) the file as before.  NULL is returned for a
// big-endian file, compressed rows (RLE or RDC), deleted observations, a page
// or subheader layout not listed below, a numeric variable shorter than 3
// bytes, a character value with a byte outside ASCII, or a file whose number
// of variables or observations does not match what its header records.
//
// Layout (64-bit / 32-bit: integers of 8 / 4 bytes, page header of 40 / 24
// bytes, subheader pointers of 24 / 12 bytes):
// - meta pages (types 0x0000, 0x4000, 0x0400) hold subheaders: row size
//   (0xF7F7F7F7: row length, observations, deleted observations, rows on a
//   mix page), column size (0xF6F6F6F6: number of variables), column
//   attributes (0xFFFFFFFC: per variable offset in the row, width, type);
// - data pages (type 0x0100) hold `block count` rows after the page header;
// - mix pages (type 0x0200) hold subheaders, then rows from the next 8-byte
//   boundary, as many as the row size subheader gives for a mix page (fewer
//   on the last one);
// - pages of type 0x9000 hold no rows.
//
// Numbers: a variable of width w (3-8) holds the w most significant bytes
// of a double; the rest are zero.  A NaN is a missing value whose kind is
// the complement of byte 6 (0: ._, 1: ., 2-27: .A-.Z; the codes of '_' and
// 'A'-'Z' themselves are read the same way); any other code is `.`.
// `miss` holds the double sasonr uses for `.`, `._`, `.A`, ..., `.Z` (28).
//
// Characters: trailing blanks and NUL bytes dropped, the value ends at its
// first NUL byte.  Each column keeps a dictionary of its distinct values; a
// CHARSXP is made once per distinct value and the column is filled by code.

#include <cpp11.hpp>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <deque>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

namespace {

struct col_info {
  uint64_t off = 0;
  uint32_t width = 0;
  int type = 0;  // 1 numeric, 2 character
};

struct char_col {
  std::unordered_map<std::string_view, int> index;
  std::deque<std::string> store;
  std::vector<int> codes;
  std::string_view last;
  int last_code = -1;
};

uint64_t le_uint(const unsigned char* p, int n) {
  uint64_t v = 0;
  for (int i = n - 1; i >= 0; i--) v = (v << 8) | p[i];
  return v;
}

struct file_closer {
  FILE* f;
  ~file_closer() {
    if (f) fclose(f);
  }
};

}  // namespace

[[cpp11::register]]
SEXP sas7bdat_read_cpp(std::string path, int ncol, cpp11::integers sel,
                       cpp11::doubles miss) {
  {
    uint16_t probe = 1;
    unsigned char b0;
    std::memcpy(&b0, &probe, 1);
    if (b0 != 1 || miss.size() != 28) return R_NilValue;
  }
  FILE* fp = std::fopen(path.c_str(), "rb");
  if (!fp) return R_NilValue;
  file_closer closer{fp};

  unsigned char h[1024];
  if (std::fread(h, 1, sizeof h, fp) < 300) return R_NilValue;
  static const unsigned char magic[8] = {0x53, 0x41, 0x53, 0x20,
                                         0x46, 0x49, 0x4c, 0x45};
  if (std::memcmp(h + 84, magic, 8) != 0) return R_NilValue;
  const bool u64 = h[32] == 0x33;
  const int a1 = h[35] == 0x33 ? 4 : 0;
  if (h[37] != 1) return R_NilValue;  // big-endian
  const uint64_t hdr_len = le_uint(h + 196 + a1, 4);
  const uint64_t page_size = le_uint(h + 200 + a1, 4);
  const uint64_t page_count = le_uint(h + 204 + a1, u64 ? 8 : 4);
  const int isz = u64 ? 8 : 4;
  const uint64_t phs = u64 ? 40 : 24;
  const uint64_t psz = u64 ? 24 : 12;
  if (page_size < phs || page_size > (1u << 26) || hdr_len < 300) {
    return R_NilValue;
  }

  std::vector<col_info> cols;
  uint64_t row_len = 0, total = 0, deleted = 0, mix_rows = 0;
  int64_t ncol_file = -1;
  bool have_rowsize = false;

  const int nsel = sel.size();
  std::vector<int> selv(nsel);
  for (int j = 0; j < nsel; j++) {
    selv[j] = sel[j];
    if (selv[j] < 0 || selv[j] >= ncol) return R_NilValue;
  }
  std::vector<std::vector<double>> num(nsel);
  std::vector<char_col> chr(nsel);
  bool ready = false;
  uint64_t nread = 0;

  std::vector<unsigned char> page(page_size);
  const double* missv = REAL(miss.data());

  auto prepare = [&]() -> bool {
    if (!have_rowsize || ncol_file != ncol || (int64_t)cols.size() != ncol ||
        deleted != 0 || row_len == 0 || row_len > page_size) {
      return false;
    }
    for (const col_info& c : cols) {
      // no overflow: off <= row_len before width <= row_len - off
      if (c.off > row_len || c.width > row_len - c.off) return false;
      if (c.type == 1) {
        if (c.width < 3 || c.width > 8) return false;
      } else if (c.type != 2) {
        return false;
      }
    }
    for (int j = 0; j < nsel; j++) {
      if (cols[selv[j]].type == 1) num[j].reserve(total);
      else chr[j].codes.reserve(total);
    }
    ready = true;
    return true;
  };

  // one row: false when a value is not handled
  auto read_row = [&](const unsigned char* row) -> bool {
    for (int j = 0; j < nsel; j++) {
      const col_info& c = cols[selv[j]];
      const unsigned char* p = row + c.off;
      if (c.type == 1) {
        uint64_t v = 0;
        std::memcpy(reinterpret_cast<unsigned char*>(&v) + (8 - c.width), p,
                    c.width);
        double d;
        std::memcpy(&d, &v, 8);
        if (std::isnan(d)) {
          unsigned tag = (~(v >> 40)) & 0xFF;
          int k = 0;  // '.'
          if (tag == 0 || tag == '_') {
            k = 1;
          } else if (tag >= 2 && tag < 28) {
            k = 2 + (tag - 2);
          } else if (tag >= 'A' && tag <= 'Z') {
            k = 2 + (tag - 'A');
          }
          d = missv[k];
        }
        num[j].push_back(d);
      } else {
        size_t n = c.width;
        while (n > 0 && (p[n - 1] == ' ' || p[n - 1] == 0)) n--;
        for (size_t i = 0; i < n; i++) {
          if (p[i] >= 0x80) return false;
          if (p[i] == 0) {
            n = i;
            break;
          }
        }
        char_col& cc = chr[j];
        std::string_view s(reinterpret_cast<const char*>(p), n);
        if (cc.last_code >= 0 && s == cc.last) {
          cc.codes.push_back(cc.last_code);
          continue;
        }
        auto it = cc.index.find(s);
        int code;
        if (it == cc.index.end()) {
          cc.store.emplace_back(s);
          code = (int)cc.index.size();
          cc.index.emplace(std::string_view(cc.store.back()), code);
          cc.last = std::string_view(cc.store.back());
        } else {
          code = it->second;
          cc.last = it->first;
        }
        cc.last_code = code;
        cc.codes.push_back(code);
      }
    }
    return true;
  };

  auto read_rows = [&](uint64_t start, uint64_t n) -> bool {
    if (!ready && !prepare()) return false;
    if (n > total - nread) return false;
    // no overflow: start <= page_size, row_len in [1, page_size]
    if (start > page_size || n > (page_size - start) / row_len) return false;
    for (uint64_t r = 0; r < n; r++) {
      if (!read_row(page.data() + start + r * row_len)) return false;
    }
    nread += n;
    return true;
  };

  auto subheaders = [&](uint64_t nsub) -> bool {
    for (uint64_t k = 0; k < nsub; k++) {
      uint64_t po = phs + k * psz;
      if (po + psz > page_size) return false;
      uint64_t off = le_uint(&page[po], isz);
      uint64_t len = le_uint(&page[po + isz], isz);
      int comp = page[po + 2 * isz];
      if (len == 0 || comp == 1) continue;
      if (comp != 0) return false;  // compressed rows (4) or unknown
      if (off + len > page_size || len < (uint64_t)isz) return false;
      const unsigned char* s = &page[off];
      uint32_t sig = (uint32_t)le_uint(s, 4);
      if (sig == 0xF7F7F7F7u) {
        if (len < (uint64_t)(16 * isz)) return false;
        row_len = le_uint(s + 5 * isz, isz);
        total = le_uint(s + 6 * isz, isz);
        deleted = le_uint(s + 7 * isz, isz);
        mix_rows = le_uint(s + 15 * isz, isz);
        have_rowsize = true;
      } else if (sig == 0xF6F6F6F6u) {
        if (len < (uint64_t)(2 * isz)) return false;
        ncol_file = (int64_t)le_uint(s + isz, isz);
      } else if (sig == 0xFFFFFFFCu) {
        if (ready) return false;
        uint64_t step = isz + 8;
        if (len < 2 * isz + 12) return false;
        uint64_t m = (len - 2 * isz - 12) / step;
        for (uint64_t e = 0; e < m; e++) {
          const unsigned char* q = s + isz + 8 + e * step;
          col_info c;
          c.off = le_uint(q, isz);
          c.width = (uint32_t)le_uint(q + isz, 4);
          c.type = q[isz + 6];
          cols.push_back(c);
        }
      } else if (sig == 0xFFFFFFFDu) {
        // the compression method is named in the column text
        std::string_view t(reinterpret_cast<const char*>(s), len);
        if (t.find("SASYZCR") != std::string_view::npos) return false;
      }
    }
    return true;
  };

  for (uint64_t pg = 0; pg < page_count; pg++) {
    if (std::fseek(fp, (long)(hdr_len + pg * page_size), SEEK_SET) != 0) {
      return R_NilValue;
    }
    if (std::fread(page.data(), 1, page_size, fp) != page_size) {
      return R_NilValue;
    }
    unsigned type = (unsigned)le_uint(&page[phs - 8], 2);
    uint64_t blocks = le_uint(&page[phs - 6], 2);
    uint64_t nsub = le_uint(&page[phs - 4], 2);
    if (type == 0x0000 || type == 0x4000 || type == 0x0400) {
      if (!subheaders(nsub)) return R_NilValue;
    } else if (type == 0x0100) {
      if (!read_rows(phs, blocks)) return R_NilValue;
    } else if (type == 0x0200) {
      if (!subheaders(nsub)) return R_NilValue;
      uint64_t start = phs + nsub * psz;
      start = (start + 7) / 8 * 8;
      uint64_t left = total - nread;
      if (!read_rows(start, mix_rows < left ? mix_rows : left)) {
        return R_NilValue;
      }
    } else if (type == 0x9000) {
      continue;
    } else {
      return R_NilValue;
    }
  }
  if (!ready && !prepare()) return R_NilValue;
  if (nread != total) return R_NilValue;

  cpp11::writable::list out(nsel);
  for (int j = 0; j < nsel; j++) {
    if (cols[selv[j]].type == 1) {
      cpp11::writable::doubles x(num[j].size());
      if (!num[j].empty()) {
        std::memcpy(REAL(x.data()), num[j].data(), num[j].size() * sizeof(double));
      }
      std::vector<double>().swap(num[j]);
      out[j] = x;
    } else {
      char_col& cc = chr[j];
      const R_xlen_t nu = (R_xlen_t)cc.store.size();
      cpp11::writable::strings u(nu);
      R_xlen_t i = 0;
      for (const std::string& s : cc.store) {
        SET_STRING_ELT(u.data(), i++, Rf_mkCharLenCE(s.data(), (int)s.size(), CE_UTF8));
      }
      const R_xlen_t n = (R_xlen_t)cc.codes.size();
      cpp11::writable::strings x(n);
      SEXP xs = x.data();
      SEXP us = u.data();
      for (R_xlen_t r = 0; r < n; r++) {
        SET_STRING_ELT(xs, r, STRING_ELT(us, cc.codes[r]));
      }
      out[j] = x;
    }
  }
  return out;
}
