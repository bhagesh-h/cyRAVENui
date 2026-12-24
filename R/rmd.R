# Reading and writing the Rmd.
#
# The file is cut into blocks that hold its exact text, so pasting the blocks
# together gives the file back byte for byte. Only the code between the fences of
# a chunk is ever replaced.
#
# A block is a list: type ("yaml", "text" or "chunk") and text. A chunk also has
# label, options, engine, open (the fence line), code and close.

read_text <- function(path) {
  x <- readBin(path, "raw", file.size(path))
  x <- rawToChar(x)
  Encoding(x) <- "UTF-8"
  x
}

# Written beside the file and then renamed, so a crash cannot leave half a file.
write_text <- function(text, path) {
  tmp <- paste0(path, ".tmp")
  con <- file(tmp, "wb")
  writeBin(charToRaw(enc2utf8(text)), con)
  close(con)
  if (!file.rename(tmp, path)) {
    unlink(tmp)
    stop("Could not write ", path, call. = FALSE)
  }
  invisible(path)
}

text_hash <- function(text) digest::digest(enc2utf8(text), "md5", serialize = FALSE)

split_lines <- function(text) {
  if (!nzchar(text)) return(character())
  regmatches(text, gregexpr("[^\n]*\n|[^\n]+$", text))[[1]]
}

RE_FENCE <- "^[ \t>]*(`{3,}|~{3,})"
RE_CHUNK <- "^[ \t>]*(`{3,})[ \t]*\\{[ \t]*([a-zA-Z0-9_]+)([^}]*)\\}[ \t]*\r?\n?$"

parse_rmd <- function(text) {
  lines <- split_lines(text)
  blocks <- list()
  add <- function(b) blocks[[length(blocks) + 1L]] <<- b
  buf <- character()
  flush <- function() {
    if (length(buf)) add(list(type = "text", text = paste(buf, collapse = "")))
    buf <<- character()
  }
  i <- 1L
  n <- length(lines)
  if (n && grepl("^\ufeff?---[ \t]*\r?\n?$", lines[1])) {
    end <- which(grepl("^(---|\\.\\.\\.)[ \t]*\r?\n?$", lines) & seq_len(n) > 1L)
    if (length(end)) {
      add(list(type = "yaml", text = paste(lines[1:end[1]], collapse = "")))
      i <- end[1] + 1L
    }
  }
  while (i <= n) {
    ln <- lines[i]
    if (!grepl(RE_FENCE, ln)) {
      buf <- c(buf, ln); i <- i + 1L; next
    }
    # Any fence closes with at least as many marks of its own kind. A chunk
    # written inside a longer fence is an example, not a chunk.
    mark <- sub(paste0(RE_FENCE, ".*"), "\\1", sub("[\r\n]+$", "", ln))
    closing <- sprintf("^[ \t>]*[%s]{%d,}[ \t]*\r?\n?$", substr(mark, 1, 1), nchar(mark))
    j <- i + 1L
    while (j <= n && !grepl(closing, lines[j])) j <- j + 1L
    is_chunk <- grepl(RE_CHUNK, ln)
    if (!is_chunk || j > n) {
      buf <- c(buf, lines[i:min(j, n)]); i <- j + 1L; next
    }
    flush()
    code <- if (j > i + 1L) paste(lines[(i + 1L):(j - 1L)], collapse = "") else ""
    add(c(list(type = "chunk", open = ln, code = code, close = lines[j]),
          chunk_header(ln, code)))
    i <- j + 1L
  }
  flush()
  k <- which(vapply(blocks, function(b) b$type == "chunk", NA))
  # A label that is missing or used twice still needs a name on screen.
  ids <- vapply(blocks[k], function(b) b$label %||% "", "")
  ids[!nzchar(ids)] <- "unnamed"
  ids <- make.unique(ids, sep = "-")
  for (m in seq_along(k)) blocks[[k[m]]]$id <- ids[m]
  blocks
}

chunk_header <- function(open, code) {
  m <- regmatches(open, regexec(RE_CHUNK, open))[[1]]
  engine <- tolower(m[3])
  rest <- trimws(gsub("^[ \t]*,?", "", m[4]))
  label <- NULL
  opts <- list()
  if (nzchar(rest)) {
    first <- sub("^([^,=]+)(,.*)?$", "\\1", rest)
    if (!grepl("=", first) && grepl("^[^,=]+(,|$)", rest)) {
      label <- trimws(gsub("^['\"]|['\"]$", "", trimws(first)))
      rest <- trimws(sub("^[^,]+,?", "", rest))
    }
    opts <- tryCatch(as.list(str2lang(paste0("list(", rest, ")")))[-1],
                     error = function(e) list())
    if (is.null(label) && is.character(opts$label)) label <- opts$label
  }
  hash <- grep("^#\\|", sub("[\r\n]+$", "", split_lines(code)), value = TRUE)
  if (length(hash)) {
    y <- tryCatch(yaml::yaml.load(paste(sub("^#\\| ?", "", hash), collapse = "\n")),
                  error = function(e) NULL)
    if (is.list(y)) {
      names(y) <- gsub("-", ".", names(y))
      if (is.null(label) && is.character(y$label)) label <- y$label
      opts <- utils::modifyList(opts, y)
    }
  }
  list(engine = engine, label = label, options = opts)
}

format_rmd <- function(blocks) {
  paste(vapply(blocks, function(b)
    if (b$type == "chunk") paste0(b$open, b$code, b$close) else b$text, ""), collapse = "")
}

chunk_index <- function(blocks) which(vapply(blocks, function(b) b$type == "chunk", NA))
chunk_ids <- function(blocks) vapply(blocks[chunk_index(blocks)], function(b) b$id, "")
find_chunk <- function(blocks, id) {
  k <- chunk_index(blocks)
  hit <- k[vapply(blocks[k], function(b) identical(b$id, id), NA)]
  if (length(hit)) hit[1] else NA_integer_
}

# The code as the user sees it: line ends as \n and none at the end.
code_of <- function(block) sub("\n+$", "", gsub("\r\n", "\n", block$code, fixed = TRUE))

doc_eol <- function(blocks) {
  if (any(vapply(blocks, function(b) grepl("\r\n", b$text %||% b$open, fixed = TRUE), NA)))
    "\r\n" else "\n"
}

set_code <- function(blocks, id, code) {
  i <- find_chunk(blocks, id)
  stopifnot(!is.na(i))
  code <- gsub("\r\n", "\n", code, fixed = TRUE)
  code <- if (nzchar(code)) paste0(sub("\n+$", "", code), "\n") else ""
  blocks[[i]]$code <- gsub("\n", doc_eol(blocks), code, fixed = TRUE)
  blocks[[i]]$options <- chunk_header(blocks[[i]]$open, blocks[[i]]$code)$options
  blocks
}

chunk_open <- function(label, options = list()) {
  opt <- vapply(names(options), function(n)
    paste0(n, "=", paste(deparse(options[[n]]), collapse = "")), "")
  paste0("```{r ", paste(c(label, opt), collapse = ", "), "}")
}

set_chunk_options <- function(blocks, id, options) {
  i <- find_chunk(blocks, id)
  stopifnot(!is.na(i))
  b <- blocks[[i]]
  blocks[[i]]$open <- paste0(chunk_open(b$label, options), doc_eol(blocks))
  blocks[[i]]$options <- options
  blocks
}

# New chunks go before the last chunk (package versions), or after `after`.
add_chunk <- function(blocks, label, code, options = list(), after = NULL, note = NULL) {
  nl <- doc_eol(blocks)
  open <- paste0(chunk_open(label, options), nl)
  code <- gsub("\n", nl, paste0(sub("\n+$", "", code), "\n"), fixed = TRUE)
  chunk <- c(list(type = "chunk", open = open, code = code, close = paste0("```", nl), id = label),
             chunk_header(open, code))
  new <- list(chunk, list(type = "text", text = nl))
  if (length(note)) new <- c(list(list(type = "text", text = paste0(note, nl, nl))), new)
  at <- if (!is.null(after)) find_chunk(blocks, after) else NA_integer_
  if (is.na(at)) {
    last <- find_chunk(blocks, "versions")
    at <- if (is.na(last)) length(blocks) else last - 1L
    if (is.na(last) && length(blocks)) {
      # the last line of a file may have no line end
      b <- blocks[[at]]
      field <- if (b$type == "chunk") "close" else "text"
      if (!grepl("\n$", b[[field]])) blocks[[at]][[field]] <- paste0(b[[field]], nl)
      new <- c(list(list(type = "text", text = nl)), new)
    }
  } else if (at < length(blocks) && blocks[[at + 1L]]$type == "text" &&
             grepl("^[\r\n]+$", blocks[[at + 1L]]$text)) {
    at <- at + 1L
  } else {
    new <- c(list(list(type = "text", text = nl)), new)
  }
  append(blocks, new, after = at)
}

remove_chunk <- function(blocks, id) {
  i <- find_chunk(blocks, id)
  if (is.na(i)) return(blocks)
  drop <- i
  # and the blank line that was added with it
  if (i < length(blocks) && blocks[[i + 1L]]$type == "text" &&
      grepl("^\r?\n$", blocks[[i + 1L]]$text)) drop <- c(i, i + 1L)
  blocks[-drop]
}

rmd_params <- function(blocks) {
  if (!length(blocks) || blocks[[1]]$type != "yaml") return(list())
  y <- gsub("^\ufeff?---[ \t]*\r?\n|(---|\\.\\.\\.)[ \t]*\r?\n?$", "", blocks[[1]]$text)
  y <- tryCatch(yaml::yaml.load(y), error = function(e) NULL)
  p <- if (is.list(y)) y$params else NULL
  # a parameter may be written as a list with a value
  lapply(p %||% list(), function(v) if (is.list(v) && "value" %in% names(v)) v$value else v)
}

# ---- which chunk needs which ------------------------------------------------

# Names a chunk creates and names it reads, from the code alone.
code_names <- function(code) {
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return(list(sets = character(), uses = character(), ok = FALSE))
  sets <- character()
  target <- function(x) {
    while (is.call(x)) x <- x[[2]]
    if (is.symbol(x) || is.character(x)) as.character(x) else character()
  }
  walk <- function(e) {
    if (is.call(e)) {
      f <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
      if (f == "function") return()
      if (f %in% c("<-", "=", "<<-") && length(e) == 3) sets <<- c(sets, target(e[[2]]))
      if (f == "assign" && length(e) > 2 && is.character(e[[2]])) sets <<- c(sets, e[[2]])
      if (f == "for") sets <<- c(sets, as.character(e[[2]]))
      for (a in as.list(e)[-1]) if (!missing(a)) walk(a)
    }
  }
  for (e in as.list(ex)) walk(e)
  list(sets = unique(sets), uses = unique(all.names(ex)), ok = TRUE)
}

# Ids of the chunks after `id` that use something it makes, directly or through
# another chunk.
dependents <- function(blocks, id) {
  k <- chunk_index(blocks)
  ids <- chunk_ids(blocks)
  at <- match(id, ids)
  if (is.na(at)) return(character())
  info <- lapply(blocks[k], function(b) code_names(code_of(b)))
  changed <- info[[at]]$sets
  out <- character()
  for (j in seq_along(k)[seq_along(k) > at]) {
    if (any(info[[j]]$uses %in% changed)) {
      out <- c(out, ids[j])
      changed <- union(changed, info[[j]]$sets)
    }
  }
  out
}

# Ids of the chunks before `id` that make something it uses.
requirements <- function(blocks, id) {
  k <- chunk_index(blocks)
  ids <- chunk_ids(blocks)
  at <- match(id, ids)
  if (is.na(at) || at == 1L) return(character())
  info <- lapply(blocks[k], function(b) code_names(code_of(b)))
  need <- info[[at]]$uses
  out <- character()
  for (j in rev(seq_len(at - 1L))) {
    loads <- any(info[[j]]$uses %in% c("library", "require"))
    if (loads || any(info[[j]]$sets %in% need)) {
      out <- c(ids[j], out)
      need <- union(need, info[[j]]$uses)
    }
  }
  out
}
