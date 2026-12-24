# The project folder: the Rmd, the settings of each step, and undo.

Project <- R6::R6Class("Project", public = list(
  dir = NULL, file = NULL, state_dir = NULL, blocks = list(), steps = list(), styles = list(),
  options = list(), version = 0L, disk_hash = NULL, pos = 0L, last_key = NULL, last_time = 0,

  initialize = function(dir) {
    self$dir <- normalizePath(dir, mustWork = TRUE)
    self$file <- file.path(self$dir, "analysis.Rmd")
    self$state_dir <- file.path(self$dir, ".cyravenui")
    for (d in c("history", "cache")) dir.create(file.path(self$state_dir, d), recursive = TRUE, showWarnings = FALSE)
    unlink(list.files(self$cache(), full.names = TRUE))
    if (file.exists(self$file)) self$load()
  },
  cache = function() file.path(self$state_dir, "cache"),
  path = function(...) file.path(self$dir, ...),
  exists = function() length(self$blocks) > 0,

  load = function() {
    text <- read_text(self$file)
    self$blocks <- parse_rmd(text)
    self$disk_hash <- text_hash(text)
    s <- read_json(file.path(self$state_dir, "session.json"))
    self$steps <- as_steps(s$steps)
    self$styles <- s$styles %||% list()
    self$options <- s$options %||% list()
    self$version <- as.integer(s$version %||% 0L)
    self$prune()
    h <- self$history_files()
    self$pos <- as.integer(s$pos %||% if (length(h)) max(h) else 0L)
    if (!length(h)) self$push_history()
  },
  params = function() rmd_params(self$blocks),
  ids = function() chunk_ids(self$blocks),
  code = function(id) {
    i <- find_chunk(self$blocks, id)
    if (is.na(i)) NULL else code_of(self$blocks[[i]])
  },
  chunk = function(id) { i <- find_chunk(self$blocks, id); if (is.na(i)) NULL else self$blocks[[i]] },

  # A step has controls as long as its chunk is the one the controls wrote.
  kind = function(id) {
    s <- self$steps[[id]]
    if (is.null(s)) return("code")
    s$kind
  },
  is_code_step = function(id) {
    s <- self$steps[[id]]
    is.null(s) || !identical(s$hash, text_hash(self$code(id) %||% ""))
  },
  settings = function(id) self$steps[[id]]$settings %||% list(),

  add_step = function(kind, name, settings, after = NULL, save = TRUE) {
    id <- slug(name)
    taken <- self$ids()
    if (id %in% taken) { n <- 2L; while (paste0(id, "-", n) %in% taken) n <- n + 1L; id <- paste0(id, "-", n) }
    code <- gen_code(id, kind, settings)
    self$blocks <- add_chunk(self$blocks, id, code, gen_options(kind, settings), after)
    self$steps[[id]] <- list(kind = kind, settings = settings, hash = text_hash(code))
    if (save) self$save()
    id
  },
  update_step = function(id, settings, key = NULL, save = TRUE) {
    kind <- self$steps[[id]]$kind
    code <- gen_code(id, kind, settings)
    self$blocks <- set_code(self$blocks, id, code)
    self$blocks <- set_chunk_options(self$blocks, id, gen_options(kind, settings))
    self$steps[[id]] <- list(kind = kind, settings = settings, hash = text_hash(code))
    if (save) self$save(key)
  },
  set_step_code = function(id, code, save = TRUE) {
    self$blocks <- set_code(self$blocks, id, code)
    if (save) self$save(paste0("code:", id))
  },
  back_to_controls = function(id) {
    if (is.null(self$steps[[id]])) return(FALSE)
    self$update_step(id, self$steps[[id]]$settings)
    TRUE
  },
  remove_step = function(id) {
    self$blocks <- remove_chunk(self$blocks, id)
    self$steps[[id]] <- NULL
    self$save()
  },
  set_text = function(text) {
    self$blocks <- parse_rmd(gsub("\r\n", "\n", text, fixed = TRUE))
    self$prune()
    self$save()
  },
  prune = function() self$steps <- self$steps[names(self$steps) %in% self$ids()],

  # Another program changed the file since it was last read or written here.
  changed_on_disk = function() {
    if (!file.exists(self$file) || is.null(self$disk_hash)) return(FALSE)
    !identical(text_hash(read_text(self$file)), self$disk_hash)
  },
  save = function(key = NULL, force = FALSE) {
    if (!force && self$changed_on_disk()) stop(conflict_error())
    text <- format_rmd(self$blocks)
    if (!identical(text_hash(text), self$disk_hash) || !file.exists(self$file)) write_text(text, self$file)
    self$disk_hash <- text_hash(text)
    self$version <- self$version + 1L
    # fast typing in one control is one step back
    now <- as.numeric(Sys.time())
    same <- !is.null(key) && identical(key, self$last_key) && now - self$last_time < 3
    self$last_key <- key; self$last_time <- now
    self$push_history(replace = same)
    self$write_state()
    invisible(self$version)
  },
  write_state = function() write_text(to_json(list(
    version = self$version, pos = self$pos, steps = self$steps, styles = self$styles, options = self$options),
    pretty = TRUE), file.path(self$state_dir, "session.json")),

  history_files = function() {
    f <- list.files(file.path(self$state_dir, "history"), "^[0-9]+[.]json$")
    sort(as.integer(sub("[.]json$", "", f)))
  },
  history_path = function(n) file.path(self$state_dir, "history", sprintf("%06d.json", n)),
  push_history = function(replace = FALSE) {
    h <- self$history_files()
    unlink(self$history_path(h[h > self$pos]))
    if (!replace || self$pos <= 1L) self$pos <- self$pos + 1L
    write_text(to_json(list(rmd = format_rmd(self$blocks), steps = self$steps)), self$history_path(self$pos))
    old <- h[h <= self$pos - 200L]
    if (length(old)) unlink(self$history_path(old))
  },
  can = function(by) (self$pos + by) %in% self$history_files(),
  undo = function(by = -1L) {
    if (!self$can(by)) return(FALSE)
    if (self$changed_on_disk()) stop(conflict_error())
    s <- read_json(self$history_path(self$pos + by))
    self$pos <- self$pos + as.integer(by)
    self$blocks <- parse_rmd(s$rmd)
    self$steps <- as_steps(s$steps)
    write_text(s$rmd, self$file)
    self$disk_hash <- text_hash(s$rmd)
    self$last_key <- NULL
    self$version <- self$version + 1L
    self$write_state()
    TRUE
  }
))

conflict_error <- function() structure(class = c("cy_conflict", "error", "condition"), list(
  message = "analysis.Rmd was changed by another program.", call = NULL))

# JSON has no difference between list() and c(); steps are always named lists.
as_steps <- function(x) lapply(x %||% list(), function(s) { s$settings <- as.list(s$settings); s })

# ---- what is in a results folder --------------------------------------------

is_results <- function(dir) file.exists(file.path(dir, "00_run/txt/run_manifest.txt")) ||
  file.exists(file.path(dir, "session_state.RData")) || dir.exists(file.path(dir, "04_populations"))

NOT_MARKERS <- c("umap_1", "umap_2", "event_index", "file_event", "sampling_weight", "cluster")

scan_results <- function(dir, samples_file) {
  have <- vapply(TABLES, function(t) file.exists(file.path(dir, t$file)), NA)
  out <- list(dir = dir, tables = names(TABLES)[have])
  s <- if (file.exists(samples_file)) tryCatch(
    utils::read.csv(samples_file, check.names = FALSE, colClasses = "character"), error = function(e) NULL)
  if (!is.null(s)) {
    if (is.null(s$sample_id) && !is.null(s$file)) s$sample_id <- sub("[.]fcs$", "", basename(s$file), ignore.case = TRUE)
    out$samples <- s
    out$columns <- names(s)
  }
  if (have[["cells"]]) {
    h <- data.table::fread(file.path(dir, TABLES$cells$file), nrows = 500, data.table = FALSE)
    n <- vapply(h, is.numeric, NA)
    out$markers <- setdiff(names(h)[n], c(NOT_MARKERS, names(s)))
    out$cell_columns <- setdiff(names(h)[!n], c("file", "panel"))
  }
  if (have[["freq"]]) {
    f <- utils::read.csv(file.path(dir, TABLES$freq$file), check.names = FALSE, colClasses = c(sample_id = "character"))
    out$populations <- unique(f$population)
    out$panels <- unique(stats::na.omit(f$panel))
    out$passed <- unique(f$sample_id[f$qc_status == "pass" & !f$is_control])
  }
  m <- file.path(dir, "00_run/txt/run_manifest.txt")
  if (file.exists(m)) {
    l <- readLines(m, warn = FALSE)
    get <- function(k) trimws(sub("^[^:]+:", "", grep(paste0("^ *", k, ":"), l, value = TRUE)[1]))
    out$manifest <- list(status = get("status"), started = get("started_utc"), version = get("cyRAVEN"))
  }
  out
}

# Which columns say group, donor and visit, from their names and contents.
guess_columns <- function(s) {
  if (is.null(s)) return(list())
  lv <- function(n) length(unique(s[[n]][nzchar(s[[n]]) & !is.na(s[[n]])]))
  pick <- function(names) { k <- intersect(names, names(s)); k <- k[vapply(k, lv, 0L) > 1L]; if (length(k)) k[1] }
  drop_null(list(group = pick(c("cohort", "group", "condition", "study", "diagnosis", "treatment", "arm")),
                 donor = if ("patient_id" %in% names(s)) "patient_id" else pick(c("donor", "donor_id", "subject", "subject_id", "patient")),
                 visit = pick(c("timepoint", "visit", "time", "day", "batch"))))
}

# A sample sheet from the results, for a folder that came without one.
derive_samples <- function(results, file) {
  p <- file.path(results, TABLES$cells$file)
  f <- file.path(results, TABLES$freq$file)
  ids <- if (file.exists(f)) unique(utils::read.csv(f, colClasses = c(sample_id = "character"))$sample_id) else character()
  s <- data.frame(sample_id = ids)
  if (file.exists(p)) {
    cells <- data.table::fread(p, data.table = FALSE, colClasses = list(character = "sample_id"))
    keep <- names(cells)[vapply(names(cells), function(n) n != "sample_id" && !is.numeric(cells[[n]]) &&
      n != "population_label" && !anyDuplicated(unique(cells[c("sample_id", n)])$sample_id), NA)]
    u <- unique(cells[c("sample_id", keep)])
    s <- if (length(ids)) merge(s, u, by = "sample_id", all.x = TRUE) else u
  }
  if (!nrow(s)) return(FALSE)
  utils::write.csv(s, file, row.names = FALSE, na = "")
  TRUE
}

# ---- quality summary --------------------------------------------------------

quality_summary <- function(dir) {
  rd <- function(f) { p <- file.path(dir, f); if (file.exists(p)) utils::read.csv(p, check.names = FALSE, colClasses = c(sample_id = "character")) }
  out <- list()
  q <- rd(TABLES$qc$file)
  if (!is.null(q)) {
    control <- if (is.null(q$is_control)) FALSE else q$is_control %in% TRUE
    bad <- q[q$qc_status != "pass" & !control, ]
    out$samples <- list(title = "Samples that failed the staining check", n = nrow(bad), of = nrow(q),
      rows = data.frame(sample = bad$sample_id, reason = sub(" - FAILED.*", "", bad$verdict)),
      note = "They are left out of the tests and the UMAP.")
  }
  t <- rd(TABLES$thresholds$file)
  if (!is.null(t)) {
    w <- t[t$needs_review %in% TRUE & t$qc_status == "pass", ]
    out$cuts <- list(title = "Cuts that need a look", n = nrow(w), of = sum(t$qc_status == "pass"),
      rows = data.frame(sample = w$sample_id, marker = w$marker, reason = paste("placed by", gsub("_", " ", w$source))),
      note = "No clear minimum was found between negative and positive cells.")
  }
  u <- rd("02_gating/csv/threshold_uncertainty.csv")
  if (!is.null(u) && !is.null(t)) {
    ok <- unique(t$sample_id[t$qc_status == "pass"])
    w <- u[u$sample_id %in% ok & is.finite(u$bootstrap_valley_rate) & u$bootstrap_valley_rate < 0.8, ]
    out$unstable <- list(title = "Cuts that are not stable", n = nrow(w), of = sum(u$sample_id %in% ok),
      rows = data.frame(sample = w$sample_id, marker = w$marker,
                        reason = sprintf("found in %.0f%% of repeats", 100 * w$bootstrap_valley_rate)),
      note = "The cut was not found again when the cells were drawn anew.")
  }
  f <- rd(TABLES$freq$file)
  if (!is.null(f) && "detection" %in% names(f)) {
    w <- f[f$qc_status == "pass" & !(f$is_control %in% TRUE) & f$detection != "quantified", ]
    out$rare <- list(title = "Frequencies based on very few cells", n = nrow(w),
      of = sum(f$qc_status == "pass" & !(f$is_control %in% TRUE)),
      rows = data.frame(sample = w$sample_id, population = w$population, reason = paste0(w$detection, " (", w$count, " cells)")),
      note = "Read these values with care.")
  }
  out
}
