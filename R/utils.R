`%||%` <- function(a, b) if (is.null(a)) b else a

app_file <- function(...) system.file(..., package = "cyRAVENui")

read_json <- function(path, default = list()) {
  if (!file.exists(path)) return(default)
  tryCatch(jsonlite::fromJSON(read_text(path), simplifyVector = TRUE, simplifyDataFrame = FALSE,
                              simplifyMatrix = FALSE), error = function(e) default)
}

to_json <- function(x, ...) as.character(
  jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, ...))

# A name for a chunk or file made from free text.
slug <- function(x, sep = "-") {
  x <- iconv(as.character(x), to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("[^A-Za-z0-9]+", sep, x)
  x <- tolower(gsub(paste0("^", sep, "+|", sep, "+$"), "", x))
  if (nzchar(x)) x else "step"
}

plural <- function(n, one, many = paste0(one, "s"))
  paste(format(n, big.mark = ","), if (n == 1) one else many)

drop_null <- function(x) x[!vapply(x, is.null, NA)]
