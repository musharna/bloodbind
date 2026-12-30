#' Find the Blood compiler
#'
#' Looks at the `BLOOD_BIN` environment variable, then the `PATH`, then `~/.blood/bin/blood`.
#' @return The path of the `blood` program. An error if there is none.
#' @export
blood_path <- function() {
  set <- Sys.getenv("BLOOD_BIN")
  if (nzchar(set)) {
    if (!file.exists(set)) stop("BLOOD_BIN is set to ", set, ", which does not exist", call. = FALSE)
    return(normalizePath(set))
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
    stop_in_full(what, " failed:\n", paste(out, collapse = "\n"))
  }
  invisible(out)
}

# R cuts error messages at 1,000 characters, which can lose the compiler's advice.
stop_in_full <- function(...) {
  old <- options(warning.length = 8170L)
  on.exit(options(old))
  stop(..., call. = FALSE)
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
  exports <- grep(export_line, code, perl = TRUE)
  if (!length(exports)) stop('the code has no `@export("name")` function', call. = FALSE)

  dir <- tempfile("bloodbind_")
  dir.create(file.path(dir, "blood"), recursive = TRUE)
  id <- basename(dir)
  file_name <- if (!is.null(file) && grepl("^\\w+\\.blood$", basename(file))) basename(file) else "code.blood"
  if (file_name == "package.blood") file_name <- "code.blood"
  original <- file.path(dir, file_name)
  writeLines(code, original, useBytes = TRUE)
  # The prefix keeps an export called `gamma` or `crc32` from reaching a C function of that name.
  prefix <- "bloodbind_"
  code[exports] <- sub('(@export\\(\\s*")', paste0("\\1", prefix), code[exports])
  # On the first line, so that line numbers in error messages match the user's code.
  if (!any(grepl("^\\s*namespace\\b", code))) code[1] <- paste0("namespace ", id, "; ", code[1])
  writeLines(code, file.path(dir, "blood", file_name), useBytes = TRUE)
  writeLines(manifest(id, paste0(prefix, "*"), deps), file.path(dir, "blood", "package.blood"), useBytes = TRUE)

  if (length(deps)) {
    run(blood_path(), c("pkg", "lock"), file.path(dir, "blood"), "Fetching the packages in `deps`")
  }
  header <- file.path(dir, "blood_api.h")
  blood_build(file.path(dir, "blood"), id, header, file.path(dir, "libblood_code.a"), cpu)
  funs <- describe_all(header, original, prefix)
  writeLines(generate_c(funs, readLines(header), id), file.path(dir, "glue.c"))
  file.copy(system.file("include", "bloodbind.h", package = "bloodbind", mustWork = TRUE), dir)
  writeLines("PKG_LIBS = libblood_code.a -lm", file.path(dir, "Makevars"))
  lib <- paste0(id, .Platform$dynlib.ext)
  run(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", "-o", lib, "glue.c"), dir, "Compiling the C code")

  dll <- dyn.load(file.path(dir, lib))
  native <- getDLLRegisteredRoutines(dll)$.Call
  # `size` expressions find base R first, even if the Blood code exports a function called `length`.
  scope <- list2env(unclass(native), parent = baseenv())
  made <- new.env(parent = scope)
  eval(parse(text = generate_r(funs), keep.source = FALSE), made)
  created <- vapply(funs, `[[`, "", "name", USE.NAMES = FALSE)
  for (s in created) {
    f <- get(s, made, inherits = FALSE)
    environment(f) <- scope
    assign(s, f, envir = env)
  }
  invisible(created)
}

manifest <- function(name, symbols, deps = character()) {
  c("Package {", sprintf('    name: "%s"', name),
    sprintf('    ffi: Ffi { symbols: ["%s"] }', symbols),
    if (length(deps)) c("    deps: [", paste0("        ", deps), "    ]"),
    "}")
}
