header <- function(proto) c("#include <stdint.h>", proto, "extern int32_t blood_last_trap_code(void);")
one <- function(proto, doc = character()) {
  f <- parse_header(header(proto))[[1]]
  describe(f, parse_doc(doc, f$symbol))
}

test_that("the header is read without the runtime's own functions", {
  f <- parse_header(header(c("extern void a_go(const double *xs_ptr, size_t xs_len, int32_t *n);", "extern bool a_none(void);")))
  expect_named(f, c("a_go", "a_none"))
  expect_equal(vapply(f$a_go$params, `[[`, "", "kind"), c("slice", "ref"))
  expect_equal(vapply(f$a_go$params, `[[`, "", "name"), c("xs", "n"))
  expect_length(f$a_none$params, 0)
})

test_that("unsupported signatures are refused by name", {
  for (p in c("const char *s", "void *p", "int32_t (*cb)(int32_t)", "const a_Pt *p", "const uint8_t *p")) {
    expect_error(parse_header(header(sprintf("extern void a_f(%s);", p))), "cannot call `a_f`", info = p)
  }
  expect_error(parse_header(header("extern const uint8_t *a_f(void);")), "cannot")
})

test_that("mistakes in `@r` lines are reported", {
  out <- "extern uint64_t a_f(const uint8_t *s_ptr, size_t s_len, uint8_t *out_ptr, size_t out_len);"
  expect_equal(one(out, "@r out: string")$params[[2]]$role, "string")
  expect_error(one(out, "@r nope: string"), "names no parameter")
  expect_error(one(out, "@r out: text"), "cannot read")
  expect_error(one(out, "@r out string"), "cannot read")
  expect_error(one(out, c("@r out: raw", "@r out: string")), "two `@r` lines")
  expect_error(one(out, "@r s: string"), "needs a `mut")
  expect_error(one(out, "@r s: size 3"), "needs a `mut` slice")
  expect_error(one(out, "@r out: size length("), "not one R expression")
  expect_error(one(out, "@r s: allow-na"), "allow-na")
  expect_error(one(out, "@r s: strings"), "followed by its offsets")
  expect_error(one("extern void a_f(uint8_t *out_ptr, size_t out_len);", "@r out: string"), "must return the length")
  two <- "extern uint64_t a_f(uint8_t *out_ptr, size_t out_len, double *x_ptr, size_t x_len);"
  expect_error(one(two, "@r out: raw"), "cannot be combined")
})

test_that("argument names that R reserves still work", {
  skip_without_blood()
  e <- new.env()
  blood_source('
/// @r out: size `next`
@export("rs_fill")
pub fn fill(repeat_: i32, next: u32, mut out: [i32]) { for i in 0..out.len() { out[i] = repeat_ } }',
               env = e)
  expect_identical(e$rs_fill(7L, 2), c(7L, 7L))
  blood_source('
@export("rs_add")
pub fn add(next: i32, function: i32) -> i32 { next + function }', env = e)
  expect_identical(e$rs_add(1L, 2L), 3L)
})

test_that("compiler errors and missing exports are passed on", {
  skip_without_blood()
  expect_error(blood_source("pub fn f() {}"), "no `@export")
  expect_error(blood_source('@export("x_f")\npub fn f() -> i32 { "a" }'), "Compiling the Blood code failed")
  expect_error(blood_source(), "either")
})
