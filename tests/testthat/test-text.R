test_that("text of any length comes back whole", {
  skip_without_blood()
  expect_identical(fx_repeat("ab", 3), "ababab")
  for (n in c(127, 128, 129, 5000)) expect_identical(fx_repeat("ab", n), strrep("ab", n))
  expect_identical(fx_repeat("x", 0), "")
  expect_identical(fx_zeros(0), raw())
  expect_identical(fx_zeros(300), raw(300))
})

test_that("text crosses as UTF-8 whatever its encoding in R", {
  skip_without_blood()
  u <- "\u00e9\u6f22\U1F9EC"
  expect_identical(fx_repeat(u, 1), u)
  latin <- iconv("\u00e9", "UTF-8", "latin1")
  expect_identical(Encoding(latin), "latin1")
  expect_equal(fx_nbytes(c(latin, u, "", "abc")), c(2, 9, 0, 3))
  expect_identical(fx_repeat(latin, 1), "\u00e9")
})

test_that("text the session cannot read is refused, not rewritten", {
  skip_without_blood()
  expect_error(fx_nbytes(c("a", "caf\xe9")), "not valid UTF-8 \\(element 2\\)")
  old <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", old))
  native <- rawToChar(as.raw(c(0x63, 0xc3, 0xa9)))
  marked <- native
  Encoding(marked) <- "UTF-8"
  Sys.setlocale("LC_CTYPE", "C")
  expect_error(fx_nbytes(native), "locale cannot read")
  expect_identical(fx_nbytes(marked), 3L)
  expect_identical(fx_nbytes("plain"), 5L)
})

test_that("missing or malformed text is refused", {
  skip_without_blood()
  expect_error(fx_repeat(NA_character_, 1), "missing value")
  expect_error(fx_nbytes(c("a", NA)), "element 2")
  expect_error(fx_nbytes(1), "character vector")
  expect_error(fx_repeat(c("a", "b"), 1), "single value")
  expect_length(fx_nbytes(character()), 0)
  expect_identical(fx_as_text(charToRaw("ok")), "ok")
  expect_error(fx_as_text(as.raw(c(65, 0, 66))), "zero byte")
  for (bad in list(0xff, c(0xc0, 0x80), c(0xed, 0xa0, 0x80), c(0xe6, 0xbc), c(0xf4, 0x90, 0x80, 0x80))) {
    expect_error(fx_as_text(as.raw(bad)), "not valid UTF-8")
  }
})
