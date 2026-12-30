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

test_that("mistakes that would give a wrong answer are refused", {
  sized <- "extern double a_f(const double *xs_ptr, size_t xs_len, double *value_ptr, size_t value_len);"
  expect_error(one(sized, "@r value: size length(x)"), "uses `x`, which is not one of the arguments")
  expect_error(one(sized, "@r value: size length(xs)"), "rename the parameter `value`")
  expect_equal(one(sub("double a_f", "void a_f", sized), "@r value: size length(xs) # note")$params[[2]]$size, "length(xs)")
})

test_that("a raw pointer is not mistaken for a `mut` number", {
  f <- parse_header(header("extern void a_f(double *p, uint64_t n);"))[[1]]
  sig <- function(...) signature_text(c(...))
  expect_silent(check_signature(f, sig("pub fn f(mut p: f64, // first", "  n: u64) {")))
  for (type in c("MutPtr<f64>", "std.ffi.MutPtr<f64>", "Option<MutPtr<f64>>", "mut_f64", "Alias")) {
    expect_error(check_signature(f, sig(sprintf("pub fn f(p: %s, n: u64) {", type))), "`p` is a pointer in C", info = type)
  }
  skip_without_blood()
  expect_error(blood_source('@export("p_f")
pub fn f(p: std.ffi.MutPtr<f64>, n: u64) { provide { std.Unsafe } { for i in 0..n { p.add(i).write(7.0) } } }'),
               "cannot call `p_f`: `p` is a pointer in C")
})

test_that("`@r` lines are never dropped silently", {
  file <- tempfile(fileext = ".blood")
  on.exit(unlink(file))
  writeLines(c("/// @r out: size 1", "// a note", '@inline @export( "a_f" )', "pub fn f(mut out: [f64]) {}"), file)
  expect_equal(read_annotations(file)$a_f$specs, c(out = "size 1"))
  writeLines(c("/// @r out: size 1", "", '@export("a_f")', "pub fn f(mut out: [f64]) {}"), file)
  expect_error(read_annotations(file), ":1: this `@r` line is not directly above")
})

test_that("exports may share the names of C and R functions", {
  skip_without_blood()
  e <- new.env()
  blood_source('
@export("gamma")
pub fn gamma(x: f64) -> f64 { x * 100.0 }
@export("crc32")
pub fn crc(xs: [u8]) -> u32 { 42 }
@export("index")
pub fn index(x: i32) -> i32 { x + 1 }
@export("size")
pub fn size(x: i32) -> i32 { x + 2 }
/// @r out: size length(xs)
@export("length")
pub fn length(xs: [f64], mut out: [f64]) { for i in 0..xs.len() { out[i] = 1.0 } }', env = e)
  expect_equal(e$gamma(5), 500)
  expect_equal(e$crc32("hello"), 42)
  expect_equal(e$index(1L), 2)
  expect_equal(e$size(1L), 3)
  expect_equal(e$length(c(5, 6)), c(1, 1))
  expect_equal(sort(ls(e)), sort(c("crc32", "gamma", "index", "length", "size")))
})

test_that("help text is escaped for R", {
  f <- one("extern void a_f(const double *xs_ptr, size_t xs_len);", "Keeps {50%} of `xs` @ \\alpha")
  expect_true("#' Keeps \\{50\\%\\} of \\code{xs} @@ \\\\alpha" %in% roxygen_block(f, "xs"))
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
  many <- sprintf('@export("x_%d")\npub fn f%d() -> i32 { "a" }', 1:12, 1:12)
  said <- conditionMessage(tryCatch(blood_source(many), error = identity))
  expect_gt(nchar(said), 2000)
  printed <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(
    "e <- asNamespace('bloodbind')$stop_in_full; e(strrep('a', 3000), 'END')")), stdout = TRUE, stderr = TRUE,
    env = paste0("R_LIBS=", paste(.libPaths(), collapse = ":"))))
  expect_match(paste(printed, collapse = ""), "aEND")
})
