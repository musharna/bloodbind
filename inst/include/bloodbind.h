/* Copied by bloodbind. Do not edit.
   Converts between R values and the types Blood exports. Copied into each package that uses
   bloodbind, so that package does not depend on bloodbind.
   Blood never calls R: every R error below is raised before the call or after it has returned. */
#ifndef BLOODBIND_H
#define BLOODBIND_H

#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#define BB_UNUSED __attribute__((unused))
#define BB_MAX_WHOLE 9007199254740991LL /* 2^53 - 1: R may already have rounded anything larger */
#define BB_MAX_EXACT ((double) BB_MAX_WHOLE)

extern int32_t blood_last_trap_code(void);
extern const char *blood_last_trap_msg(void);

/* A trapped call returns zeros; this is the only sign that they are not an answer. */
BB_UNUSED static void bb_check_trap(void) {
  if (blood_last_trap_code() == 0) return;
  const char *msg = blood_last_trap_msg();
  if (msg == NULL || msg[0] == '\0') msg = "no message";
  Rf_error("Blood code stopped: %s", strncmp(msg, "trap: ", 6) == 0 ? msg + 6 : msg);
}

/* ---- numbers from R ---- */

BB_UNUSED static void bb_need_numeric(SEXP x, const char *arg) {
  if (Rf_inherits(x, "factor")) Rf_error("`%s` is a factor, not a number", arg);
  if (Rf_inherits(x, "integer64")) Rf_error("`%s` is an integer64; convert it with as.numeric()", arg);
  if (TYPEOF(x) == LGLSXP) /* a bare NA is logical in R */
    for (R_xlen_t i = 0; i < XLENGTH(x); i++)
      if (LOGICAL_ELT(x, i) == NA_LOGICAL) Rf_error("`%s` has a missing value (element %.0f)", arg, (double) i + 1);
  if (TYPEOF(x) != REALSXP && TYPEOF(x) != INTSXP)
    Rf_error("`%s` must be numeric, not %s", arg, Rf_type2char(TYPEOF(x)));
}

/* One element as a double. */
BB_UNUSED static double bb_real_at(SEXP x, R_xlen_t i) {
  if (TYPEOF(x) == REALSXP) return REAL_ELT(x, i);
  int v = INTEGER_ELT(x, i);
  return v == NA_INTEGER ? NA_REAL : (double) v;
}

BB_UNUSED static double bb_whole_at(SEXP x, R_xlen_t i, const char *arg, double lo, double hi) {
  double v = bb_real_at(x, i);
  if (ISNAN(v)) Rf_error("`%s` has a missing value (element %.0f)", arg, (double) i + 1);
  if (v != trunc(v)) {
    /* 0.1 * 3 * 10 would print as "3" */
    if (fabs(v - nearbyint(v)) < 1e-5 * fmax(1, fabs(v)))
      Rf_error("`%s` must hold whole numbers; element %.0f is %.17g", arg, (double) i + 1, v);
    Rf_error("`%s` must hold whole numbers; element %.0f is %g", arg, (double) i + 1, v);
  }
  if (v < lo || v > hi)
    Rf_error("`%s` is out of range: element %.0f is %.0f, allowed %.0f to %.0f", arg, (double) i + 1, v, lo, hi);
  return v;
}

BB_UNUSED static void bb_need_one(SEXP x, const char *arg) {
  if (XLENGTH(x) != 1) Rf_error("`%s` must be a single value, not length %.0f", arg, (double) XLENGTH(x));
}

/* R gives a non-NULL placeholder address for empty vectors; Blood expects NULL. */
#define BB_PTR(p, n) ((n) == 0 ? NULL : (p))

/* A result buffer: `ptr` is what Blood writes to, `sexp` the R vector it ends up in. */
#define BB_BUF(tag, ctype) typedef struct { SEXP sexp; ctype *ptr; size_t n; } bb_buf_##tag;

/* Types stored in R as something else: converted element by element, with range checks. */
#define BB_CONVERTED(tag, ctype, LO, HI, RTYPE, ACCESS, CHECK64)                                      \
  BB_BUF(tag, ctype)                                                                                  \
  BB_UNUSED static ctype *bb_read_##tag(SEXP x, const char *arg, size_t *n) {                         \
    bb_need_numeric(x, arg);                                                                          \
    *n = (size_t) XLENGTH(x);                                                                         \
    if (*n == 0) return NULL;                                                                         \
    ctype *out = (ctype *) R_alloc(*n, sizeof(ctype));                                                \
    for (size_t i = 0; i < *n; i++) out[i] = (ctype) bb_whole_at(x, (R_xlen_t) i, arg, LO, HI);       \
    return out;                                                                                       \
  }                                                                                                   \
  BB_UNUSED static ctype bb_scalar_##tag(SEXP x, const char *arg) {                                   \
    bb_need_numeric(x, arg);                                                                          \
    bb_need_one(x, arg);                                                                              \
    return (ctype) bb_whole_at(x, 0, arg, LO, HI);                                                    \
  }                                                                                                   \
  BB_UNUSED static void bb_fits_##tag(ctype v, const char *what) {                                    \
    if (CHECK64 && (v > (ctype) BB_MAX_WHOLE || ((LO) < 0 && v < (ctype) -BB_MAX_WHOLE)))             \
      Rf_error("`%s` is %.0f, too large for R to hold exactly", what, (double) v);                    \
  }                                                                                                   \
  BB_UNUSED static SEXP bb_wrap_##tag(ctype v, const char *what) {                                    \
    bb_fits_##tag(v, what);                                                                           \
    SEXP s = PROTECT(Rf_allocVector(RTYPE, 1));                                                       \
    ACCESS(s)[0] = v;                                                                                 \
    UNPROTECT(1);                                                                                     \
    return s;                                                                                         \
  }                                                                                                   \
  BB_UNUSED static bb_buf_##tag bb_new_##tag(size_t n) {                                              \
    bb_buf_##tag b = {Rf_allocVector(RTYPE, (R_xlen_t) n), NULL, n};                                  \
    PROTECT(b.sexp);                                                                                  \
    if (n) {                                                                                          \
      b.ptr = (ctype *) R_alloc(n, sizeof(ctype));                                                    \
      memset(b.ptr, 0, n * sizeof(ctype));                                                            \
    }                                                                                                 \
    UNPROTECT(1);                                                                                     \
    return b;                                                                                         \
  }                                                                                                   \
  BB_UNUSED static bb_buf_##tag bb_copy_##tag(SEXP x, const char *arg) {                              \
    size_t n;                                                                                         \
    ctype *p = bb_read_##tag(x, arg, &n);                                                             \
    bb_buf_##tag b = {Rf_allocVector(RTYPE, (R_xlen_t) n), p, n};                                     \
    return b;                                                                                         \
  }                                                                                                   \
  BB_UNUSED static SEXP bb_done_##tag(bb_buf_##tag b, const char *what) {                             \
    for (size_t i = 0; i < b.n; i++) {                                                                \
      bb_fits_##tag(b.ptr[i], what);                                                                  \
      ACCESS(b.sexp)[i] = b.ptr[i];                                                                   \
    }                                                                                                 \
    return b.sexp;                                                                                    \
  }

#define BB_IN_CONVERTED(tag, ctype)                                                                   \
  BB_UNUSED static const ctype *bb_in_##tag(SEXP x, const char *arg, size_t *n) {                     \
    return bb_read_##tag(x, arg, n);                                                                  \
  }

BB_CONVERTED(i8, int8_t, INT8_MIN, INT8_MAX, INTSXP, INTEGER, 0)
BB_CONVERTED(i16, int16_t, INT16_MIN, INT16_MAX, INTSXP, INTEGER, 0)
BB_CONVERTED(u16, uint16_t, 0, UINT16_MAX, INTSXP, INTEGER, 0)
BB_CONVERTED(u32, uint32_t, 0, UINT32_MAX, REALSXP, REAL, 0)
BB_CONVERTED(i64, int64_t, -BB_MAX_EXACT, BB_MAX_EXACT, REALSXP, REAL, 1)
BB_CONVERTED(u64, uint64_t, 0, BB_MAX_EXACT, REALSXP, REAL, 1)
BB_IN_CONVERTED(i8, int8_t)
BB_IN_CONVERTED(i16, int16_t)
BB_IN_CONVERTED(u16, uint16_t)
BB_IN_CONVERTED(u32, uint32_t)
BB_IN_CONVERTED(i64, int64_t)
BB_IN_CONVERTED(u64, uint64_t)

/* ---- f64: read in place; NA travels as a NaN ---- */

BB_BUF(f64, double)

BB_UNUSED static void bb_need_real(SEXP x, const char *arg) {
  if (TYPEOF(x) == LGLSXP) { /* a bare NA, or a vector of them, is logical in R */
    for (R_xlen_t i = 0; i < XLENGTH(x); i++)
      if (LOGICAL_ELT(x, i) != NA_LOGICAL) Rf_error("`%s` must be numeric, not logical", arg);
    return;
  }
  bb_need_numeric(x, arg);
}

BB_UNUSED static void bb_fill_f64(SEXP x, double *out, size_t n) {
  if (TYPEOF(x) == REALSXP) { if (n) memcpy(out, REAL(x), n * sizeof(double)); return; }
  for (size_t i = 0; i < n; i++) out[i] = TYPEOF(x) == LGLSXP ? NA_REAL : bb_real_at(x, (R_xlen_t) i);
}

BB_UNUSED static const double *bb_in_f64(SEXP x, const char *arg, size_t *n) {
  bb_need_real(x, arg);
  *n = (size_t) XLENGTH(x);
  if (*n == 0) return NULL;
  if (TYPEOF(x) == REALSXP) return REAL(x);
  double *out = (double *) R_alloc(*n, sizeof(double));
  bb_fill_f64(x, out, *n);
  return out;
}

BB_UNUSED static double bb_scalar_f64(SEXP x, const char *arg) {
  bb_need_real(x, arg);
  bb_need_one(x, arg);
  return TYPEOF(x) == LGLSXP ? NA_REAL : bb_real_at(x, 0);
}

BB_UNUSED static SEXP bb_wrap_f64(double v, const char *what) { (void) what; return Rf_ScalarReal(v); }

BB_UNUSED static bb_buf_f64 bb_new_f64(size_t n) {
  bb_buf_f64 b = {Rf_allocVector(REALSXP, (R_xlen_t) n), NULL, n};
  b.ptr = BB_PTR(REAL(b.sexp), n);
  if (n) memset(b.ptr, 0, n * sizeof(double));
  return b;
}

BB_UNUSED static bb_buf_f64 bb_copy_f64(SEXP x, const char *arg) {
  bb_need_real(x, arg);
  bb_buf_f64 b = bb_new_f64((size_t) XLENGTH(x));
  bb_fill_f64(x, b.ptr, b.n);
  return b;
}

BB_UNUSED static SEXP bb_done_f64(bb_buf_f64 b, const char *what) { (void) what; return b.sexp; }

/* ---- f32: copied, rounded to single precision ---- */

BB_BUF(f32, float)

BB_UNUSED static float bb_narrow(double v, const char *arg, size_t i) {
  if (ISNAN(v)) return NAN;
  if (R_FINITE(v) && fabs(v) > FLT_MAX)
    Rf_error("`%s` is too large for f32: element %.0f is %g", arg, (double) i + 1, v);
  return (float) v;
}

BB_UNUSED static float *bb_read_f32(SEXP x, const char *arg, size_t *n) {
  const double *in = bb_in_f64(x, arg, n);
  if (*n == 0) return NULL;
  float *out = (float *) R_alloc(*n, sizeof(float));
  for (size_t i = 0; i < *n; i++) out[i] = bb_narrow(in[i], arg, i);
  return out;
}

BB_UNUSED static const float *bb_in_f32(SEXP x, const char *arg, size_t *n) { return bb_read_f32(x, arg, n); }
BB_UNUSED static float bb_scalar_f32(SEXP x, const char *arg) { return bb_narrow(bb_scalar_f64(x, arg), arg, 0); }
BB_UNUSED static SEXP bb_wrap_f32(float v, const char *what) { (void) what; return Rf_ScalarReal((double) v); }

BB_UNUSED static bb_buf_f32 bb_new_f32(size_t n) {
  bb_buf_f32 b = {PROTECT(Rf_allocVector(REALSXP, (R_xlen_t) n)), NULL, n};
  if (n) {
    b.ptr = (float *) R_alloc(n, sizeof(float));
    memset(b.ptr, 0, n * sizeof(float));
  }
  UNPROTECT(1);
  return b;
}

BB_UNUSED static bb_buf_f32 bb_copy_f32(SEXP x, const char *arg) {
  size_t n;
  float *p = bb_read_f32(x, arg, &n);
  bb_buf_f32 b = {Rf_allocVector(REALSXP, (R_xlen_t) n), p, n};
  return b;
}

BB_UNUSED static SEXP bb_done_f32(bb_buf_f32 b, const char *what) {
  (void) what;
  for (size_t i = 0; i < b.n; i++) REAL(b.sexp)[i] = (double) b.ptr[i];
  return b.sexp;
}

/* ---- i32: read in place; R's NA is the smallest i32, so it is refused unless allowed ---- */

BB_BUF(i32, int32_t)

BB_UNUSED static const int32_t *bb_in_i32(SEXP x, const char *arg, size_t *n, int allow_na) {
  if (TYPEOF(x) == LGLSXP && allow_na) {
    bb_need_real(x, arg);
  } else {
    bb_need_numeric(x, arg);
  }
  *n = (size_t) XLENGTH(x);
  if (*n == 0) return NULL;
  if (TYPEOF(x) == INTSXP) {
    const int *p = INTEGER(x);
    if (!allow_na)
      for (size_t i = 0; i < *n; i++)
        if (p[i] == NA_INTEGER) Rf_error("`%s` has a missing value (element %.0f)", arg, (double) i + 1);
    return (const int32_t *) p;
  }
  int32_t *out = (int32_t *) R_alloc(*n, sizeof(int32_t));
  for (size_t i = 0; i < *n; i++) {
    if (allow_na && (TYPEOF(x) == LGLSXP || ISNAN(REAL_ELT(x, (R_xlen_t) i)))) out[i] = NA_INTEGER;
    else out[i] = (int32_t) bb_whole_at(x, (R_xlen_t) i, arg, -INT_MAX, INT_MAX);
  }
  return out;
}

BB_UNUSED static int32_t bb_scalar_i32(SEXP x, const char *arg, int allow_na) {
  size_t n;
  bb_need_one(x, arg);
  return bb_in_i32(x, arg, &n, allow_na)[0];
}

BB_UNUSED static void bb_not_na(int32_t v, const char *what) {
  if (v == NA_INTEGER) Rf_error("`%s` is -2147483648, which R would read as NA", what);
}

BB_UNUSED static SEXP bb_wrap_i32(int32_t v, const char *what, int allow_na) {
  if (!allow_na) bb_not_na(v, what);
  return Rf_ScalarInteger(v);
}

BB_UNUSED static bb_buf_i32 bb_new_i32(size_t n) {
  bb_buf_i32 b = {Rf_allocVector(INTSXP, (R_xlen_t) n), NULL, n};
  b.ptr = BB_PTR(INTEGER(b.sexp), n);
  if (n) memset(b.ptr, 0, n * sizeof(int32_t));
  return b;
}

BB_UNUSED static bb_buf_i32 bb_copy_i32(SEXP x, const char *arg, int allow_na) {
  size_t n;
  const int32_t *p = bb_in_i32(x, arg, &n, allow_na);
  bb_buf_i32 b = bb_new_i32(n);
  if (n) memcpy(b.ptr, p, n * sizeof(int32_t));
  return b;
}

BB_UNUSED static SEXP bb_done_i32(bb_buf_i32 b, const char *what, int allow_na) {
  if (!allow_na)
    for (size_t i = 0; i < b.n; i++) bb_not_na(b.ptr[i], what);
  return b.sexp;
}

/* ---- bool ---- */

BB_BUF(bool, bool)

BB_UNUSED static bool *bb_read_bool(SEXP x, const char *arg, size_t *n) {
  if (TYPEOF(x) != LGLSXP) Rf_error("`%s` must be logical, not %s", arg, Rf_type2char(TYPEOF(x)));
  *n = (size_t) XLENGTH(x);
  if (*n == 0) return NULL;
  bool *out = (bool *) R_alloc(*n, sizeof(bool));
  for (size_t i = 0; i < *n; i++) {
    int v = LOGICAL_ELT(x, (R_xlen_t) i);
    if (v == NA_LOGICAL) Rf_error("`%s` has a missing value (element %.0f)", arg, (double) i + 1);
    out[i] = v != 0;
  }
  return out;
}

BB_UNUSED static const bool *bb_in_bool(SEXP x, const char *arg, size_t *n) { return bb_read_bool(x, arg, n); }

BB_UNUSED static bool bb_scalar_bool(SEXP x, const char *arg) {
  size_t n;
  bb_need_one(x, arg);
  return bb_read_bool(x, arg, &n)[0];
}

BB_UNUSED static SEXP bb_wrap_bool(bool v, const char *what) { (void) what; return Rf_ScalarLogical(v); }

BB_UNUSED static bb_buf_bool bb_new_bool(size_t n) {
  bb_buf_bool b = {PROTECT(Rf_allocVector(LGLSXP, (R_xlen_t) n)), NULL, n};
  if (n) {
    b.ptr = (bool *) R_alloc(n, sizeof(bool));
    memset(b.ptr, 0, n * sizeof(bool));
  }
  UNPROTECT(1);
  return b;
}

BB_UNUSED static bb_buf_bool bb_copy_bool(SEXP x, const char *arg) {
  size_t n;
  bool *p = bb_read_bool(x, arg, &n);
  bb_buf_bool b = {Rf_allocVector(LGLSXP, (R_xlen_t) n), p, n};
  return b;
}

BB_UNUSED static SEXP bb_done_bool(bb_buf_bool b, const char *what) {
  (void) what;
  for (size_t i = 0; i < b.n; i++) LOGICAL(b.sexp)[i] = b.ptr[i];
  return b.sexp;
}

/* ---- u8: raw vectors and strings ---- */

BB_BUF(u8, uint8_t)

BB_UNUSED static int bb_valid_utf8(const uint8_t *p, size_t n) {
  size_t i = 0;
  while (i < n) {
    uint8_t c = p[i];
    size_t len = c < 0x80 ? 1 : c >= 0xC2 && c <= 0xDF ? 2 : (c & 0xF0) == 0xE0 ? 3 : c >= 0xF0 && c <= 0xF4 ? 4 : 0;
    if (len == 0 || len > n - i) return 0;
    for (size_t k = 1; k < len; k++) if ((p[i + k] & 0xC0) != 0x80) return 0;
    if ((c == 0xE0 && p[i + 1] < 0xA0) || (c == 0xED && p[i + 1] > 0x9F) ||
        (c == 0xF0 && p[i + 1] < 0x90) || (c == 0xF4 && p[i + 1] > 0x8F)) return 0;
    i += len;
  }
  return 1;
}

BB_UNUSED static const char *bb_utf8(SEXP s, const char *arg, R_xlen_t i) {
  if (s == NA_STRING) Rf_error("`%s` has a missing value (element %.0f)", arg, (double) i + 1);
  if (Rf_getCharCE(s) == CE_BYTES) Rf_error("`%s` has a string with no known encoding (element %.0f)", arg, (double) i + 1);
  const char *in = CHAR(s), *p = in, *out = in;
  while (*p && (unsigned char) *p < 0x80) p++;
  if (!*p) return in;
  if (Rf_getCharCE(s) == CE_NATIVE) {
    /* Bytes the session's locale cannot read are replaced, here by "." and then by "?". */
    out = Rf_reEnc(in, CE_NATIVE, CE_UTF8, 2);
    if (strcmp(out, Rf_reEnc(in, CE_NATIVE, CE_UTF8, 3)) != 0)
      Rf_error("`%s` has text this session's locale cannot read (element %.0f); set its Encoding()", arg, (double) i + 1);
  } else if (Rf_getCharCE(s) != CE_UTF8) {
    out = Rf_translateCharUTF8(s);
  }
  if (!bb_valid_utf8((const uint8_t *) out, strlen(out)))
    Rf_error("`%s` has text that is not valid UTF-8 (element %.0f); set its Encoding()", arg, (double) i + 1);
  return out;
}

BB_UNUSED static const uint8_t *bb_in_u8(SEXP x, const char *arg, size_t *n) {
  if (TYPEOF(x) == RAWSXP) {
    *n = (size_t) XLENGTH(x);
    return BB_PTR(RAW(x), *n);
  }
  if (TYPEOF(x) != STRSXP) Rf_error("`%s` must be a string or raw vector, not %s", arg, Rf_type2char(TYPEOF(x)));
  bb_need_one(x, arg);
  const char *s = bb_utf8(STRING_ELT(x, 0), arg, 0);
  *n = strlen(s);
  return BB_PTR((const uint8_t *) s, *n);
}

BB_UNUSED static uint8_t bb_scalar_u8(SEXP x, const char *arg) {
  bb_need_numeric(x, arg);
  bb_need_one(x, arg);
  return (uint8_t) bb_whole_at(x, 0, arg, 0, 255);
}

BB_UNUSED static SEXP bb_wrap_u8(uint8_t v, const char *what) { (void) what; return Rf_ScalarInteger(v); }

BB_UNUSED static bb_buf_u8 bb_new_u8(size_t n) {
  bb_buf_u8 b = {Rf_allocVector(RAWSXP, (R_xlen_t) n), NULL, n};
  b.ptr = BB_PTR(RAW(b.sexp), n);
  if (n) memset(b.ptr, 0, n);
  return b;
}

BB_UNUSED static bb_buf_u8 bb_copy_u8(SEXP x, const char *arg) {
  size_t n;
  const uint8_t *p = bb_in_u8(x, arg, &n);
  bb_buf_u8 b = bb_new_u8(n);
  if (n) memcpy(b.ptr, p, n);
  return b;
}

BB_UNUSED static SEXP bb_done_u8(bb_buf_u8 b, const char *what) { (void) what; return b.sexp; }

/* A character vector as one block of UTF-8 bytes. String i is bytes[offsets[i] .. offsets[i + 1]]. */
typedef struct { const uint8_t *bytes; size_t n_bytes; const int64_t *offsets; size_t n_offsets; } bb_strings;

BB_UNUSED static bb_strings bb_in_strings(SEXP x, const char *arg) {
  if (TYPEOF(x) != STRSXP) Rf_error("`%s` must be a character vector, not %s", arg, Rf_type2char(TYPEOF(x)));
  R_xlen_t n = XLENGTH(x);
  const char **parts = (const char **) R_alloc((size_t) n + 1, sizeof(char *));
  int64_t *offsets = (int64_t *) R_alloc((size_t) n + 1, sizeof(int64_t));
  offsets[0] = 0;
  for (R_xlen_t i = 0; i < n; i++) {
    parts[i] = bb_utf8(STRING_ELT(x, i), arg, i);
    offsets[i + 1] = offsets[i] + (int64_t) strlen(parts[i]);
  }
  size_t total = (size_t) offsets[n];
  uint8_t *bytes = total ? (uint8_t *) R_alloc(total, 1) : NULL;
  for (R_xlen_t i = 0; i < n; i++)
    if (offsets[i + 1] > offsets[i]) memcpy(bytes + offsets[i], parts[i], (size_t) (offsets[i + 1] - offsets[i]));
  bb_strings out = {bytes, total, offsets, (size_t) n + 1};
  return out;
}

/* ---- sizes and results of unknown length ---- */

BB_UNUSED static size_t bb_size(SEXP x, const char *arg) {
  if (TYPEOF(x) != REALSXP && TYPEOF(x) != INTSXP) Rf_error("the size of `%s` must be a number", arg);
  if (XLENGTH(x) != 1) Rf_error("the size of `%s` must be a single number", arg);
  double v = bb_real_at(x, 0);
  if (ISNAN(v) || v < 0 || v != trunc(v) || v > (double) R_XLEN_T_MAX)
    Rf_error("the size of `%s` must be a whole number, zero or more", arg);
  return (size_t) v;
}

/* Zeroed, so that a function which reports more than it wrote cannot reveal old memory. */
BB_UNUSED static uint8_t *bb_bytes(size_t n) {
  uint8_t *p = (uint8_t *) R_alloc(n, 1);
  memset(p, 0, n);
  return p;
}

BB_UNUSED static size_t bb_result_size(uint64_t n) {
  if (n > (uint64_t) R_XLEN_T_MAX) Rf_error("the result needs %.0f bytes, more than R can hold", (double) n);
  return (size_t) n;
}

BB_UNUSED static SEXP bb_out_raw(const uint8_t *p, size_t n) {
  SEXP s = Rf_allocVector(RAWSXP, (R_xlen_t) n);
  if (n) memcpy(RAW(s), p, n);
  return s;
}

BB_UNUSED static SEXP bb_out_string(const uint8_t *p, size_t n) {
  if (n > INT_MAX) Rf_error("the result has %.0f bytes, too long for one R string", (double) n);
  if (n && memchr(p, 0, n)) Rf_error("the result has a zero byte, which an R string cannot hold; use `raw`");
  if (!bb_valid_utf8(p, n)) Rf_error("the result is not valid UTF-8 text; use `raw`");
  SEXP c = PROTECT(Rf_mkCharLenCE(n ? (const char *) p : "", (int) n, CE_UTF8));
  SEXP s = Rf_ScalarString(c);
  UNPROTECT(1);
  return s;
}

#endif
