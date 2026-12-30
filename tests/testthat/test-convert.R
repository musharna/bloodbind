test_that("numbers of every size make the round trip, up to their limits", {
  skip_without_blood()
  limits <- list(i8 = c(-128, 127), i16 = c(-32768, 32767), i32 = c(-2147483647, 2147483647),
                 i64 = c(1 - 2^53, 2^53 - 1), u8 = c(0, 255), u16 = c(0, 65535), u32 = c(0, 2^32 - 1), u64 = c(0, 2^53 - 1))
  for (type in names(limits)) {
    f <- get(paste0("fx_id_", type))
    for (v in limits[[type]]) expect_equal(f(v), v, info = type)
    lo <- limits[[type]][1]; hi <- limits[[type]][2]
    expect_error(f(hi + 1), "out of range", info = type)
    expect_error(f(lo - 1), "out of range", info = type)
    expect_error(f(1.5), "whole numbers", info = type)
    expect_error(f(NA_real_), "missing value", info = type)
    expect_error(f(NA), "missing value", info = type)
    expect_error(f("1"), "must be numeric", info = type)
    expect_error(f(1:2), "single value", info = type)
    expect_error(f(numeric()), "single value", info = type)
  }
  expect_identical(fx_id_i32(5L), 5L)
  expect_identical(fx_id_bool(TRUE), TRUE)
  expect_error(fx_id_bool(NA), "missing value")
  expect_error(fx_id_bool(1), "must be logical")
})

test_that("doubles keep NA, NaN and infinities", {
  skip_without_blood()
  expect_identical(fx_id_f64(NA_real_), NA_real_)
  expect_identical(fx_id_f64(NA), NA_real_)
  expect_identical(fx_id_f64(NaN), NaN)
  expect_identical(fx_id_f64(-Inf), -Inf)
  expect_identical(fx_rev_f64(c(1, NA, NaN, Inf)), c(Inf, NaN, NA, 1))
  expect_true(is.na(fx_sum(c(1, NA))))
  expect_equal(fx_id_f32(0.1), 0.1, tolerance = 1e-7)
  expect_true(is.nan(fx_id_f32(NA)))
  expect_error(fx_sum(TRUE), "must be numeric, not logical")
  expect_error(fx_id_f32(1e300), "too large for f32")
  expect_identical(fx_id_f32(-Inf), -Inf)
  # Prints as 3 unless enough digits are shown.
  expect_error(fx_id_i32(0.1 * 3 * 10), "3.0000000000000004", fixed = TRUE)
})

test_that("vectors of every kind come back reversed", {
  skip_without_blood()
  x <- c(3, 0, 1, 2)
  for (type in c("f64", "f32", "i16", "i32", "i64", "u32")) {
    f <- get(paste0("fx_rev_", type))
    expect_equal(f(x), rev(x), info = type)
    expect_equal(f(as.integer(x)), rev(x), info = type)
    expect_length(f(x[0]), 0)
  }
  expect_identical(fx_rev_bool(c(TRUE, TRUE, FALSE)), c(FALSE, TRUE, TRUE))
  expect_identical(fx_rev_bool(logical()), logical())
  expect_identical(fx_rev_u8(as.raw(1:3)), as.raw(3:1))
  expect_identical(fx_rev_u8(raw()), raw())
  expect_error(fx_rev_bool(c(TRUE, NA)), "element 2")
})

test_that("compact and long vectors are read correctly", {
  skip_without_blood()
  expect_equal(fx_sum(1:1000000), 500000500000)
  expect_equal(fx_sum(numeric()), 0)
  expect_equal(fx_len_f64(numeric(3e6)), 3e6)
})

test_that("types that only look numeric are refused", {
  skip_without_blood()
  expect_error(fx_sum(factor(c("b", "a"))), "is a factor")
  expect_error(fx_rev_i64(structure(1, class = "integer64")), "integer64")
  expect_error(fx_sum(NULL), "must be numeric")
  expect_error(fx_sum(list(1)), "must be numeric")
})

test_that("integer NA is refused unless the function allows it", {
  skip_without_blood()
  expect_error(fx_rev_i32(c(1L, NA)), "`xs` has a missing value \\(element 2\\)")
  expect_equal(fx_missing(c(1L, NA, NA)), 2)
  expect_equal(fx_missing(c(1, NA, 3)), 1)
  expect_equal(fx_missing(NA), 1)
  expect_error(fx_na_int(), "would read as NA")
})

test_that("a changed argument is returned and the caller's copy is left alone", {
  skip_without_blood()
  x <- c(1, 2); y <- x
  expect_identical(fx_bump_f64(x), c(2, 3))
  expect_identical(x, c(1, 2))
  expect_identical(y, c(1, 2))
  i <- 1:3
  expect_identical(fx_bump_i32(i), 2:4)
  expect_identical(i, 1:3)
  expect_identical(fx_count(1L), list(value = FALSE, n = 2L))
})

test_that("several results come back as a named list", {
  skip_without_blood()
  expect_identical(fx_both(c(1, 2)), list(value = 2, out = c(2, 4)))
  expect_identical(fx_span(4L), list(score = 4L, from = 7, share = 0.5, ok = TRUE))
})

test_that("whole numbers too large for R stop with an error", {
  skip_without_blood()
  expect_error(fx_big(), "too large for R")
  expect_error(fx_big_negative(), "too large for R")
})
