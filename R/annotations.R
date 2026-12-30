# Reads doc comments above `@export` functions. A line `/// @r name: spec` tells bloodbind how to
# treat one parameter; every other `///` line becomes the R help text.

blood_files <- function(dir) {
  files <- list.files(dir, "\\.blood$", recursive = TRUE, full.names = TRUE)
  files[basename(files) != "package.blood" & !grepl("/\\.blood/", files)]
}

export_line <- '^\\s*(?:@\\w+(?:\\([^)]*\\))?\\s+)*@export\\(\\s*"([^"]+)"\\s*\\).*$'

read_annotations <- function(files) {
  out <- list()
  for (f in files) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    used <- integer()
    for (at in grep(export_line, lines, perl = TRUE)) {
      symbol <- sub(export_line, "\\1", lines[at], perl = TRUE)
      block <- at
      while (block[1] > 1L && grepl("^\\s*(//|@)", lines[block[1] - 1L])) block <- c(block[1] - 1L, block)
      end <- at
      while (end < length(lines) && !grepl("\\bfn\\b", lines[end])) end <- end + 1L
      used <- c(used, block, at:end)
      doc <- lines[unique(c(block, at:end))]
      doc <- sub("^\\s*/// ?", "", doc[grepl("^\\s*///", doc)])
      if (!is.null(out[[symbol]])) stop("`", symbol, "` is exported twice", call. = FALSE)
      signature <- signature_text(lines[end:min(length(lines), end + 99L)])
      out[[symbol]] <- c(parse_doc(doc, symbol), signature = signature)
    }
    stray <- setdiff(grep("^\\s*/// ?@r\\b", lines), used)
    if (length(stray)) {
      stop(basename(f), ":", stray[1], ": this `@r` line is not directly above an `@export` function", call. = FALSE)
    }
  }
  out
}

# The parameter list of the function that starts on the first line, without comments.
signature_text <- function(lines) {
  text <- gsub("\\s+", " ", paste(sub("//.*$", "", lines), collapse = " "))
  text <- sub("^.*?\\bfn\\b", "", text, perl = TRUE)
  at <- regexpr("(\\((?:[^()]++|(?1))*+\\))", text, perl = TRUE)
  if (at < 0) "" else regmatches(text, at)
}

# `mut x: f64` and `x: MutPtr<f64>` look the same in the C header, but only the first is one value.
check_signature <- function(fun, signature) {
  for (p in fun$params) {
    if (p$kind != "ref") next
    if (!grepl(sprintf("\\bmut %s ?: ?%s ?[,)]", p$name, p$tag), signature)) {
      stop("bloodbind cannot call `", fun$name, "`: `", p$name, "` is a pointer in C. Declare it as `mut ", p$name,
           ": ", p$tag, "` for one value or `mut ", p$name, ": [", p$tag, "]` for many.", call. = FALSE)
    }
  }
}

parse_doc <- function(doc, symbol) {
  is_spec <- grepl("^@r\\b", doc)
  specs <- lapply(doc[is_spec], function(line) {
    m <- regmatches(line, regexec("^@r (\\w+): *(size .+|string|raw|strings|allow-na)\\s*$", line))[[1]]
    if (!length(m)) {
      stop("`", symbol, "`: cannot read `/// ", line, "`. Write `/// @r name: spec`, where spec is ",
           "`size <R expression>`, `string`, `raw`, `strings` or `allow-na`.", call. = FALSE)
    }
    m[2:3]
  })
  list(doc = doc[!is_spec],
       specs = stats::setNames(vapply(specs, function(s) trimws(s[2]), ""), vapply(specs, `[`, "", 1L)))
}

# Merges a header prototype with its annotations into one description of the call.
describe <- function(fun, ann) {
  sym <- fun$name
  specs <- if (is.null(ann)) character() else ann$specs
  fail <- function(...) stop("`", sym, "`: ", ..., call. = FALSE)
  names_ <- vapply(fun$params, `[[`, "", "name")
  if (anyDuplicated(names(specs))) fail("`", names(specs)[anyDuplicated(names(specs))], "` has two `@r` lines")
  unknown <- setdiff(names(specs), names_)
  if (length(unknown)) fail("`@r ", unknown[1], "` names no parameter")
  out <- list()
  i <- 1L
  while (i <= length(fun$params)) {
    p <- fun$params[[i]]
    spec <- if (p$name %in% names(specs)) specs[[p$name]] else ""
    p$role <- if (p$mutable) "inout" else "in"
    p$allow_na <- spec == "allow-na"
    if (startsWith(spec, "size ")) {
      if (!(p$kind == "slice" && p$mutable)) fail("`size` needs a `mut` slice, and `", p$name, "` is not one")
      p$role <- "out"
      p$size <- sub("^size\\s+", "", spec)
      parsed <- tryCatch(parse(text = p$size, keep.source = FALSE), error = function(e) NULL)
      if (length(parsed) != 1L) fail("`", p$size, "` is not one R expression")
      p$size <- paste(deparse(parsed[[1]], width.cutoff = 500L, backtick = TRUE), collapse = "\n")
      p$size_uses <- all.vars(parsed[[1]])
    } else if (spec %in% c("string", "raw")) {
      if (!(p$kind == "slice" && p$mutable && p$tag == "u8")) fail("`", spec, "` needs a `mut [u8]` parameter")
      if (!(fun$ret$kind == "scalar" && fun$ret$tag == "u64")) {
        fail("with `@r ", p$name, ": ", spec, "` the function must return the length it needs, as u64")
      }
      p$role <- spec
    } else if (spec == "strings") {
      nxt <- if (i < length(fun$params)) fun$params[[i + 1L]]
      if (!(p$kind == "slice" && !p$mutable && p$tag == "u8" && !is.null(nxt) && nxt$kind == "slice" &&
            !nxt$mutable && nxt$tag %in% c("i64", "u64"))) {
        fail("`strings` needs `", p$name, ": [u8]` followed by its offsets as `[u64]` or `[i64]`")
      }
      if (nxt$name %in% names(specs)) fail("`", nxt$name, "` holds the offsets of `", p$name, "` and takes no `@r` line")
      p$role <- "strings"
      p$offset_ctype <- nxt$ctype
      i <- i + 1L
    } else if (p$allow_na && !p$tag %in% c("i32")) {
      fail("`allow-na` is for i32: f64 and f32 always accept NA, and `", p$tag, "` cannot hold one")
    }
    out[[length(out) + 1L]] <- p
    i <- i + 1L
  }
  roles <- vapply(out, `[[`, "", "role")
  known <- vapply(out[!roles %in% c("out", "string", "raw")], `[[`, "", "name")
  for (p in out[roles == "out"]) {
    unknown <- setdiff(p$size_uses, known)
    if (length(unknown)) fail("the size of `", p$name, "` uses `", unknown[1], "`, which is not one of the arguments")
  }
  returned <- vapply(out[roles %in% c("inout", "out")], `[[`, "", "name")
  if (fun$ret$kind != "void" && "value" %in% returned) {
    fail("rename the parameter `value`: the returned list uses that name for the function's own result")
  }
  if (any(roles %in% c("string", "raw")) && sum(roles %in% c("string", "raw", "inout", "out")) > 1L) {
    fail("a `string` or `raw` result cannot be combined with another `mut` parameter")
  }
  fun$params <- out
  fun$doc <- if (is.null(ann)) character() else ann$doc
  fun
}
