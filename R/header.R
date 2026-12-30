# Reads the C header written by `blood build --emit-header`.

runtime_symbols <- c("blood_thread_enter", "blood_thread_leave", "blood_last_trap_code",
                     "blood_last_trap_msg", "blood_cdylib_last_trap")

# C scalar type -> short tag used by the helpers in bloodbind.h
scalar_tags <- c(double = "f64", float = "f32", bool = "bool",
                 int8_t = "i8", int16_t = "i16", int32_t = "i32", int64_t = "i64",
                 uint8_t = "u8", uint16_t = "u16", uint32_t = "u32", uint64_t = "u64")

# `prefix` is what blood_source() puts before each exported name; messages and R functions drop it.
parse_header <- function(lines, prefix = "") {
  text <- paste(lines, collapse = "\n")
  text <- gsub("(?s)/\\*.*?\\*/", " ", text, perl = TRUE)
  structs <- parse_structs(text)
  protos <- regmatches(text, gregexpr("(?m)^extern (?!\")[^;]+;", text, perl = TRUE))[[1]]
  funs <- lapply(protos, parse_prototype, structs = structs, prefix = prefix)
  names(funs) <- vapply(funs, `[[`, "", "symbol")
  funs[setdiff(names(funs), runtime_symbols)]
}

parse_structs <- function(text) {
  re <- "typedef struct (\\w+) \\{([^{}]*)\\} \\1;"
  hits <- regmatches(text, gregexpr(re, text, perl = TRUE))[[1]]
  out <- lapply(hits, function(h) {
    fields <- trimws(strsplit(sub(re, "\\2", h, perl = TRUE), ";")[[1]])
    fields <- fields[nzchar(fields)]
    m <- regmatches(fields, regexec("^(\\w+) (\\w+)$", fields))
    flat <- all(lengths(m) == 3L) && all(vapply(m, function(x) x[2] %in% names(scalar_tags), NA))
    if (!flat) return(NULL)  # refused where it is used, with the function's name
    stats::setNames(scalar_tags[vapply(m, `[`, "", 2L)], vapply(m, `[`, "", 3L))
  })
  names(out) <- sub(re, "\\1", hits, perl = TRUE)
  out
}

parse_prototype <- function(proto, structs, prefix) {
  proto <- gsub("\\s+", " ", proto)
  m <- regmatches(proto, regexec("^extern (.*?)(\\w+)\\((.*)\\);$", proto, perl = TRUE))[[1]]
  if (!length(m)) stop("cannot read this line of the Blood header: ", proto, call. = FALSE)
  symbol <- m[3]
  ret <- trimws(m[2])
  if (symbol %in% runtime_symbols) return(list(symbol = symbol))
  name <- if (startsWith(symbol, prefix)) substring(symbol, nchar(prefix) + 1L) else symbol
  list(symbol = symbol, name = name, ret = return_type(ret, name, structs), params = parse_params(m[4], name))
}

return_type <- function(ret, symbol, structs) {
  if (ret == "void") return(list(kind = "void"))
  if (ret %in% names(scalar_tags)) return(list(kind = "scalar", tag = scalar_tags[[ret]]))
  if (length(structs[[ret]])) return(list(kind = "struct", ctype = ret, fields = structs[[ret]]))
  unsupported(symbol, paste0("return type `", ret, "`"))
}

parse_params <- function(params, symbol) {
  params <- trimws(strsplit(params, ",", fixed = TRUE)[[1]])
  if (identical(params, "void") || !length(params)) return(list())
  m <- regmatches(params, regexec("^(const )?(\\w+) (\\*?)(\\w+)$", params))
  bad <- lengths(m) == 0L
  if (any(bad)) unsupported(symbol, paste0("parameter `", params[bad][1], "`"))
  out <- list()
  i <- 1L
  while (i <= length(m)) {
    is_const <- nzchar(m[[i]][2]); ctype <- m[[i]][3]; is_ptr <- nzchar(m[[i]][4]); name <- m[[i]][5]
    if (!ctype %in% names(scalar_tags)) unsupported(symbol, paste0("parameter `", params[i], "`"))
    stem <- sub("_ptr$", "", name)
    is_slice <- is_ptr && i < length(m) && m[[i + 1L]][3] == "size_t" && stem != name &&
      m[[i + 1L]][5] == paste0(stem, "_len")
    kind <- if (is_slice) "slice" else if (is_ptr) "ref" else "scalar"
    if (kind == "ref" && is_const) unsupported(symbol, paste0("parameter `", params[i], "`"))
    p <- list(name = if (is_slice) stem else name, kind = kind, tag = scalar_tags[[ctype]],
              ctype = ctype, mutable = is_ptr && !is_const)
    out[[length(out) + 1L]] <- p
    i <- i + if (is_slice) 2L else 1L
  }
  out
}

unsupported <- function(symbol, what) {
  stop("bloodbind cannot call `", symbol, "`: ", what, " is not supported.\n",
       "Supported: numbers, bool, slices of them, and returned structs whose fields are numbers or bool.",
       call. = FALSE)
}
