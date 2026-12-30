install <- function(dir, lib) {
  out <- suppressWarnings(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-docs", paste0("--library=", lib), dir),
                                  stdout = TRUE, stderr = TRUE))
  list(ok = is.null(attr(out, "status")), text = paste(out, collapse = "\n"))
}

test_that("a package with Blood code installs without bloodbind and refuses stale code", {
  skip_without_blood()
  dir <- file.path(withr_dir <- tempfile(), "bleedpkg")
  lib <- tempfile("lib")
  dir.create(dir, recursive = TRUE); dir.create(lib)
  on.exit(unlink(c(withr_dir, lib), recursive = TRUE))
  writeLines(c("Package: bleedpkg", "Version: 0.0.1", "Title: Test", "Description: Test.", "License: MIT"),
             file.path(dir, "DESCRIPTION"))
  expect_message(use_blood(dir), "Registered 1 Blood function: bleedpkg_mean")
  expect_error(use_blood(dir), "already exist")
  first <- install(dir, lib)
  expect_true(first$ok, info = first$text)
  got <- system2(file.path(R.home("bin"), "Rscript"),
                 c("--vanilla", "-e", shQuote(sprintf(
                   "library(bleedpkg, lib.loc = '%s'); cat(bleedpkg_mean(c(1, 2, 6)), 'bloodbind' %%in%% loadedNamespaces())", lib))),
                 stdout = TRUE)
  expect_equal(got[length(got)], "3 FALSE")

  code <- file.path(dir, "src", "blood", "bleedpkg.blood")
  original <- readLines(code)
  # A changed body is fine; a changed signature is not.
  writeLines(sub("total / xs.len().to_f64()", "total", original, fixed = TRUE), code)
  expect_true(install(dir, lib)$ok)
  writeLines(sub("xs: [f64]", "xs: [f32]", sub("total += x", "total += x.to_f64()", original, fixed = TRUE), fixed = TRUE), code)
  stale <- install(dir, lib)
  expect_false(stale$ok)
  expect_match(stale$text, "Run bloodbind::blood_register\\(\\)")
  expect_message(blood_register(dir), "Registered 1")
  expect_true(install(dir, lib)$ok)
})
