#' Add Blood code to an R package
#'
#' Creates `src/blood` with a small example function, the files that compile it when the package is
#' installed, and then runs [blood_register()]. Existing files are never replaced, and if anything
#' fails the package is left as it was.
#'
#' Every exported name must start with the package's name and an underscore (with any dots in the
#' name as underscores). The finished package does not need bloodbind, but installing it from source
#' needs Blood.
#'
#' A package whose compiled code is already registered in C, as Rcpp and cpp11 do, cannot be used.
#' @param path The R package's folder.
#' @return `path`, invisibly.
#' @export
use_blood <- function(path = ".") {
  pkg <- package_name(path)
  prefix <- symbol_prefix(pkg)
  src <- file.path(path, "src")
  blood_path()
  check_not_registered(src)
  files <- list(
    "blood/package.blood" = manifest(pkg, paste0(prefix, "*")),
    "blood/build.sh" = template("build.sh", pkg),
    "Makevars" = template("Makevars", pkg))
  files[[sprintf("blood/%s.blood", pkg)]] <- c(
    paste("namespace", pkg), "",
    "/// Mean of a numeric vector.",
    sprintf('@export("%smean")', prefix),
    "pub fn mean(xs: [f64]) -> f64 {",
    "    let total: f64 = 0.0",
    "    for x in xs { total += x }",
    "    total / xs.len().to_f64()",
    "}")
  new <- c(file.path("src", names(files)), generated_files)
  taken <- c(new, "src/Makevars.in", "src/Makefile")
  taken <- taken[file.exists(file.path(path, taken))]
  if (length(taken)) stop("these files already exist: ", paste(taken, collapse = ", "), call. = FALSE)

  restore <- snapshot(path, new, c("src/.gitignore", ".Rbuildignore", "NAMESPACE"))
  done <- FALSE
  on.exit(if (!done) restore())
  dir.create(file.path(src, "blood"), recursive = TRUE, showWarnings = FALSE)
  for (f in names(files)) writeLines(files[[f]], file.path(src, f))
  add_lines(file.path(src, ".gitignore"), c("*.o", "*.so", "*.a"))
  add_lines(file.path(path, ".Rbuildignore"), c("^src/.*\\.a$", "^src/blood/\\.blood$"))
  blood_register(path)
  done <- TRUE
  invisible(path)
}

generated_files <- c("src/bloodbind.c", "src/bloodbind.h", "src/blood/signatures.txt", "R/bloodbind.R")

# Returns a function that deletes the files in `new` and puts the ones in `changed` back.
snapshot <- function(path, new, changed) {
  dirs <- file.path(path, c("src/blood", "src", "R"))
  dirs <- dirs[!dir.exists(dirs)]
  changed <- file.path(path, changed)
  old <- lapply(changed, function(f) if (file.exists(f)) readBin(f, "raw", file.size(f)))
  function() {
    unlink(file.path(path, new))
    for (i in seq_along(changed)) if (is.null(old[[i]])) unlink(changed[i]) else writeBin(old[[i]], changed[i])
    unlink(dirs, recursive = TRUE)
  }
}

#' Regenerate the code that connects R and Blood
#'
#' Run this after adding, removing or changing an `@@export` function or an `@@r` line in `src/blood`.
#' It writes `src/bloodbind.c`, `src/bloodbind.h`, `src/blood/signatures.txt` and `R/bloodbind.R`,
#' and updates the exports in `NAMESPACE`. Installation stops if this step was forgotten.
#' @param path The R package's folder.
#' @return `path`, invisibly.
#' @export
blood_register <- function(path = ".") {
  pkg <- package_name(path)
  src <- normalizePath(file.path(path, "src"), mustWork = TRUE)
  check_not_registered(src)
  r_file <- file.path(path, "R", "bloodbind.R")
  for (f in c(file.path(src, c("bloodbind.c", "bloodbind.h")), r_file)) {
    if (file.exists(f) && !any(grepl("(Generated|Copied) by bloodbind", readLines(f, 2L, warn = FALSE)))) {
      stop("bloodbind needs the file name ", f, ", but that file is not its own", call. = FALSE)
    }
  }
  tmp <- tempfile("bloodbind_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  header <- file.path(tmp, "blood_api.h")
  tryCatch(
    blood_build(file.path(src, "blood"), pkg, header, file.path(tmp, "lib.a"), "generic"),
    error = function(e) {
      hint <- if (grepl("does not admit C symbol", conditionMessage(e), fixed = TRUE)) {
        paste0("\nExported names in this package must start with `", symbol_prefix(pkg), "`.")
      }
      stop(conditionMessage(e), hint, call. = FALSE)
    })
  funs <- describe_all(header, blood_files(file.path(src, "blood")))
  c_code <- generate_c(funs, readLines(header), pkg)
  r_code <- generate_r(funs, pkg)
  signatures <- run("sh", c("blood/build.sh", "signatures", header), src, "Listing the exported functions")

  removed <- setdiff(registered_names(r_file), names(funs))
  writeLines(signatures, file.path(src, "blood", "signatures.txt"), useBytes = TRUE)
  file.copy(system.file("include", "bloodbind.h", package = "bloodbind", mustWork = TRUE), src, overwrite = TRUE)
  writeLines(c_code, file.path(src, "bloodbind.c"))
  dir.create(dirname(r_file), showWarnings = FALSE)
  writeLines(r_code, r_file, useBytes = TRUE)
  update_namespace(path, pkg, names(funs), removed)
  message("Registered ", length(funs), " Blood function", if (length(funs) != 1) "s", ": ", paste(names(funs), collapse = ", "))
  invisible(path)
}

check_not_registered <- function(src) {
  for (f in setdiff(list.files(src, "\\.(c|cc|cpp|cxx|C)$"), "bloodbind.c")) {
    if (any(grepl("R_init_\\w+\\s*\\(", readLines(file.path(src, f), warn = FALSE), useBytes = TRUE))) {
      stop(f, " already registers this package's compiled functions, which bloodbind also needs to do", call. = FALSE)
    }
  }
}

registered_names <- function(r_file) {
  if (!file.exists(r_file)) return(character())
  hits <- grep("^\\S+ <- function\\(", readLines(r_file, warn = FALSE), value = TRUE)
  gsub("`", "", sub(" <- function.*$", "", hits), fixed = TRUE)
}

update_namespace <- function(path, pkg, symbols, removed) {
  file <- file.path(path, "NAMESPACE")
  old <- if (file.exists(file)) readLines(file, warn = FALSE) else character()
  if (any(grepl("^# Generated by roxygen2", old))) {
    message("NAMESPACE is managed by roxygen2: run roxygen2::roxygenise() to update it")
    return(invisible())
  }
  uses_roxygen <- any(c("Roxygen", "RoxygenNote") %in% colnames(read.dcf(file.path(path, "DESCRIPTION"))))
  # roxygen2 needs a NAMESPACE to start from, and only replaces one with this line.
  if (!length(old) && uses_roxygen) writeLines("# Generated by roxygen2: do not edit by hand\n", file)
  if (length(removed)) writeLines(old[!trimws(old) %in% sprintf("export(%s)", removed)], file)
  add_lines(file, c(sprintf("useDynLib(%s, .registration = TRUE)", pkg), sprintf("export(%s)", symbols)))
}

add_lines <- function(file, lines) {
  old <- if (file.exists(file)) readLines(file, warn = FALSE) else character()
  writeLines(c(old, setdiff(lines, old)), file)
}

package_name <- function(path) {
  file <- file.path(path, "DESCRIPTION")
  if (!file.exists(file)) stop("no DESCRIPTION file in ", path, call. = FALSE)
  unname(read.dcf(file, "Package")[1, 1])
}

symbol_prefix <- function(pkg) paste0(gsub(".", "_", pkg, fixed = TRUE), "_")

template <- function(name, pkg) {
  lines <- readLines(system.file("templates", name, package = "bloodbind", mustWork = TRUE))
  gsub("@PKG@", pkg, lines, fixed = TRUE)
}
