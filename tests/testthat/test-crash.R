test_that("a crash in Blood is an R error, and the next call works", {
  skip_without_blood()
  expect_error(fx_div(1L, 0L), "Blood code stopped: division_by_zero.*fixture|Blood code stopped: division_by_zero")
  expect_identical(fx_div(6L, 2L), 3L)
  expect_error(fx_at(c(1, 2), 2), "index 2 out of bounds for len 2")
  expect_identical(fx_at(c(1, 2), 1), 2)
  expect_error(fx_nothing(-1), "Blood code stopped")
  expect_null(fx_nothing(1))
})

test_that("error messages give the line in the user's code", {
  skip_without_blood()
  e <- new.env()
  blood_source('
@export("ln_div")
pub fn div(a: i32, b: i32) -> i32 {
    a / b
}', env = e)
  expect_error(e$ln_div(1L, 0L), "code.blood:4")
  file <- file.path(tempdir(), "mine.blood")
  writeLines(c('@export("ln_div")', "pub fn div(a: i32, b: i32) -> i32 {", "    a / b", "}"), file)
  blood_source(file = file, env = e)
  expect_error(e$ln_div(1L, 0L), "mine.blood:3")
})

test_that("two compiled pieces of code do not share crashes", {
  skip_without_blood()
  e <- new.env()
  blood_source('@export("other_div")\npub fn div(a: i32, b: i32) -> i32 { a / b }', env = e)
  expect_error(e$other_div(1L, 0L), "division_by_zero")
  expect_identical(fx_id_i32(3L), 3L)
  expect_error(fx_div(1L, 0L), "division_by_zero")
  expect_identical(e$other_div(8L, 2L), 4L)
})

test_that("calls work in forked workers", {
  skip_without_blood()
  got <- parallel::mclapply(1:4, function(i) fx_sum(c(i, i)), mc.cores = 2)
  expect_equal(unlist(got), 2 * 1:4)
})

test_that("results survive garbage collection at every allocation", {
  skip_without_blood()
  gctorture(TRUE)
  on.exit(gctorture(FALSE))
  a <- fx_both(c(1, 2)); b <- fx_span(4L); c <- fx_rev_i64(c(1, 2, 3)); d <- fx_repeat("ab", 200)
  e <- fx_nbytes(c("a", "bcd")); f <- fx_rev_bool(c(TRUE, FALSE)); g <- fx_count(1L); h <- fx_rev_f32(c(1, 2))
  # An unprotected first result would be freed and its memory handed to the second.
  two <- fx_two(10)
  gctorture(FALSE)
  expect_identical(two, list(low = c(10, 9, 8, 7), high = c(10, 11, 12, 13)))
  expect_identical(a, list(value = 2, out = c(2, 4)))
  expect_identical(b, list(score = 4L, from = 7, share = 0.5, ok = TRUE))
  expect_identical(c, c(3, 2, 1))
  expect_identical(d, strrep("ab", 200))
  expect_identical(e, c(1L, 3L))
  expect_identical(f, c(FALSE, TRUE))
  expect_identical(g, list(value = FALSE, n = 2L))
  expect_identical(h, c(2, 1))
})
