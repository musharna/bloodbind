#' Find the Blood compiler
#'
#' Looks at the `BLOOD_BIN` environment variable, then the `PATH`, then `~/.blood/bin/blood`.
#' @return The path of the `blood` program. An error if there is none.
#' @export
blood_path <- function() {
  set <- Sys.getenv("BLOOD_BIN")
  if (nzchar(set)) {
    if (!file.exists(set)) stop("BLOOD_BIN is set to ", set, ", which does not exist", call. = FALSE)
    return(set)
  }
  found <- c(unname(Sys.which("blood")), path.expand("~/.blood/bin/blood"))
  found <- found[nzchar(found) & file.exists(found)]
  if (!length(found)) {
    stop("Blood is not installed. See https://github.com/anomalyco/blood, or set BLOOD_BIN.", call. = FALSE)
  }
  found[1]
}

run <- function(cmd, args, dir, what, env = character()) {
  old <- setwd(dir)
  on.exit(setwd(old))
  out <- suppressWarnings(system2(cmd, shQuote(args), stdout = TRUE, stderr = TRUE, env = env))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0L) {
    stop(what, " failed:\n", paste(out, collapse = "\n"), call. = FALSE)
  }
  invisible(out)
}

blood_build <- function(dir, pkg, header, lib, cpu) {
  run(blood_path(), c("build", pkg, "--emit", "staticlib", "--emit-header", header, "-o", lib), dir,
      "Compiling the Blood code", env = paste0("BLOOD_CPU=", cpu))
}

#' Compile Blood code and call it from this R session
#'
#' Compiles Blood code and defines one R function for each `@export` function in it, named after
#' the exported symbol. Use [use_blood()] to put Blood code in an R package instead.
#'
#' @param code Blood code, as one string or a vector of lines. A `namespace` line is optional.
#' @param file A `.blood` file to read instead of `code`.
#' @param env Where to define the R functions.
#' @param deps Other Blood packages to use, as a character vector of `Dep { ... }` entries. They are
#'   downloaded each time, so pin a `tag` or `rev`.
#' @param cpu The processor to compile for: `"generic"` (any), or `"native"` for this computer.
#' @return The names of the functions, invisibly.
#' @examples
#' \dontrun{
#' blood_source(c(
#'   '@@export("mean_of")',
#'   'pub fn mean_of(xs: [f64]) -> f64 {',
#'   '    let total: f64 = 0.0',
#'   '    for x in xs { total += x }',
#'   '    total / xs.len().to_f64()',
#'   '}'))
#' mean_of(c(1, 2, 6))
#' }
#' @export
blood_source <- function(code = NULL, file = NULL, env = parent.frame(), deps = character(), cpu = "generic") {
  if (is.null(code) == is.null(file)) stop("give either `code` or `file`", call. = FALSE)
  if (!is.null(file)) code <- readLines(file, warn = FALSE, encoding = "UTF-8")
  code <- unlist(strsplit(enc2utf8(code), "\n", fixed = TRUE))
  symbols <- sub('^\\s*@export\\("([^"]+)"\\).*$', "\\1", grep('^\\s*@export\\("', code, value = TRUE))
  if (!length(symbols)) stop('the code has no `@export("name")` function', call. = FALSE)

  dir <- tempfile("bloodbind_")
  dir.create(file.path(dir, "blood"), recursive = TRUE)
  id <- basename(dir)
  if (!any(grepl("^\\s*namespace\\b", code))) {
    # Reuse an empty first line, so line numbers in error messages match the user's code.
    code <- c(paste("namespace", id), if (nzchar(trimws(code[1]))) code else code[-1])
  }
  source_file <- file.path(dir, "blood", "code.blood")
  writeLines(code, source_file, useBytes = TRUE)
  writeLines(manifest(id, symbols, deps), file.path(dir, "blood", "package.blood"), useBytes = TRUE)

  if (length(deps)) {
    run(blood_path(), c("pkg", "lock"), file.path(dir, "blood"), "Fetching the packages in `deps`")
  }
  header <- file.path(dir, "blood_api.h")
  blood_build(file.path(dir, "blood"), id, header, file.path(dir, "libblood_code.a"), cpu)
  funs <- describe_all(header, source_file)
  writeLines(generate_c(funs, readLines(header), id), file.path(dir, "glue.c"))
  file.copy(system.file("include", "bloodbind.h", package = "bloodbind", mustWork = TRUE), dir)
  writeLines("PKG_LIBS = libblood_code.a -lm", file.path(dir, "Makevars"))
  lib <- paste0(id, .Platform$dynlib.ext)
  run(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", "-o", lib, "glue.c"), dir, "Compiling the C code")

  dll <- dyn.load(file.path(dir, lib))
  native <- getDLLRegisteredRoutines(dll)$.Call
  scope <- list2env(unclass(native), parent = globalenv())
  eval(parse(text = generate_r(funs), keep.source = FALSE), scope)
  for (s in names(funs)) assign(s, get(s, scope, inherits = FALSE), envir = env)
  invisible(names(funs))
}

manifest <- function(name, symbols, deps = character()) {
  c("Package {", sprintf('    name: "%s"', name),
    sprintf("    ffi: Ffi { symbols: [%s] }", paste0('"', symbols, '"', collapse = ", ")),
    if (length(deps)) c("    deps: [", paste0("        ", deps), "    ]"),
    "}")
}
