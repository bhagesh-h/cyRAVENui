# The R process that runs the chunks. It is separate from the screens, so a long
# step does not freeze them and can be stopped without losing the loaded data.

Worker <- R6::R6Class("Worker", public = list(
  dir = NULL, cache = NULL, session = NULL, job = NULL, params = NULL,

  initialize = function(dir, cache, params = list()) {
    self$dir <- dir; self$cache <- cache; self$params <- params
    self$start()
  },
  start = function() {
    self$job <- NULL
    self$session <- callr::r_session$new(options = callr::r_session_options(
      env = c(callr::rcmd_safe_env(), CYRAVENUI_WORKER = "1")))
    self$session$run(function(dir, cache, params) {
      setwd(dir)
      options(width = 100, device = function(...) grDevices::pdf(NULL), cyRAVEN.verbose = "none")
      assign("params", params, envir = globalenv())
      loadNamespace("cyRAVENui")
      invisible()
    }, list(self$dir, self$cache, self$params))
  },
  set_params = function(params) {
    if (identical(params, self$params)) return(invisible())
    self$params <- params
    if (self$busy()) return(invisible())
    self$session$run(function(p) { assign("params", p, envir = globalenv()); invisible() }, list(params))
  },
  busy = function() !is.null(self$job),
  # opts: width and height in inches, dpi
  run = function(id, code, opts = list()) {
    stopifnot(!self$busy())
    file <- file.path(self$cache, paste0(slug(id), "-", as.integer(stats::runif(1, 1, 1e9)), ".png"))
    self$job <- list(id = id, file = file, code = code, started = Sys.time())
    self$session$call(function(code, file, opts) cyRAVENui:::worker_eval(code, file, opts),
                      list(code, file, opts))
  },
  # Any other function of this package, in the worker.
  call = function(id, fun, args) {
    stopifnot(!self$busy())
    self$job <- list(id = id, call = TRUE, started = Sys.time())
    self$session$call(function(fun, args) do.call(getFromNamespace(fun, "cyRAVENui"), args), list(fun, args))
  },
  # NULL while the job runs, then its result.
  poll = function() {
    if (is.null(self$job)) return(NULL)
    if (!self$session$is_alive()) {
      j <- self$job
      self$start()
      return(list(job = j, died = TRUE,
                  value = list(status = "failed", error = "The R process stopped. The data has to be loaded again: press Run all.")))
    }
    if (self$session$poll_process(0) != "ready") return(NULL)
    r <- self$session$read()
    if (is.null(r) || r$code != 200L) return(NULL)
    j <- self$job
    self$job <- NULL
    v <- if (is.null(r$error)) r$result
         else list(status = if (isTRUE(j$stopped)) "stopped" else "failed",
                   error = if (isTRUE(j$stopped)) "Stopped." else error_text(r$error))
    if (isTRUE(j$stopped) && is.list(v) && identical(v$status, "failed")) v$status <- "stopped"
    list(job = j, value = v)
  },
  stop = function() {
    if (is.null(self$job)) return(invisible())
    self$job$stopped <- TRUE
    self$session$interrupt()
  },
  restart = function() {
    try(self$session$kill(), silent = TRUE)
    self$start()
  },
  close = function() try(self$session$kill(), silent = TRUE)
))

error_text <- function(e) {
  while (!is.null(e$parent)) e <- e$parent
  m <- tryCatch(conditionMessage(e), error = function(x) "unknown error")
  gsub("\033\\[[0-9;]*m", "", m)
}

# ---- inside the worker ------------------------------------------------------

# Runs one chunk like knitr does and returns what it showed.
worker_eval <- function(code, file, opts = list()) {
  w <- opts$width %||% 7; h <- opts$height %||% 5; dpi <- opts$dpi %||% 110
  out <- character(); tables <- list(); plot <- NULL; plot_name <- NULL
  notes <- character(); error <- NULL
  t0 <- Sys.time()
  base <- tempfile(fileext = "-%d.png")
  exprs <- tryCatch(parse(text = code, keep.source = TRUE), error = function(e) e)
  if (inherits(exprs, "error"))
    return(list(status = "failed", error = sub("^<text>:", "line ", conditionMessage(exprs)), seconds = 0))
  grDevices::png(base, width = w, height = h, units = "in", res = dpi, type = "cairo")
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  show <- function(v, ex) {
    if (inherits(v, c("ggplot", "patchwork"))) {
      plot <<- v; plot_name <<- if (is.symbol(ex)) as.character(ex)
    } else if (is.data.frame(v)) {
      tables[[length(tables) + 1L]] <<- table_view(v)
    } else print(v)
  }
  add_note <- function(kind, m) notes <<- c(notes, paste0(kind, gsub("\033\\[[0-9;]*m", "", sub("\n$", "", m))))
  con <- textConnection("out", "w", local = TRUE)
  sink(con)
  tryCatch(withCallingHandlers(
    for (i in seq_along(exprs)) {
      v <- withVisible(eval(exprs[[i]], globalenv()))
      if (v$visible) show(v$value, exprs[[i]])
    },
    warning = function(w) { add_note("Warning: ", conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) { add_note("", conditionMessage(m)); invokeRestart("muffleMessage") }),
    error = function(e) error <<- error_text(e),
    interrupt = function(e) error <<- "Stopped.",
    finally = { sink(); close(con) })
  if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
  res <- list(status = if (is.null(error)) "done" else if (error == "Stopped.") "stopped" else "failed",
              error = error, output = out, notes = unique(notes), tables = tables)
  if (is.null(error) && !is.null(plot)) {
    p <- tryCatch(suppressWarnings(draw_plot(plot, file, w, h, dpi)), error = function(e) list(error = error_text(e)))
    if (!is.null(p$error)) { res$status <- "failed"; res$error <- p$error }
    else {
      res <- c(res, list(file = file, layout = p$layout, scales = p$scales, multi = inherits(plot, "patchwork"),
                         panels = if (inherits(plot, "patchwork")) length(plot) else 1L, points = p$points,
                         labels = plot_labels(plot), width = w, height = h))
      assign(".shown", plot, envir = .worker)
    }
  } else if (is.null(error) && file.exists(sprintf(base, 1L))) {
    file.copy(sprintf(base, 1L), file, overwrite = TRUE)
    res <- c(res, list(file = file, width = w, height = h, plain = TRUE))
  }
  unlink(sprintf(base, 1:20))
  res$seconds <- round(as.numeric(Sys.time() - t0, units = "secs"), 2)
  res
}
.worker <- new.env(parent = emptyenv())

table_view <- function(d, n = 500L) {
  d <- as.data.frame(d)
  v <- utils::head(d, n)
  v[] <- lapply(v, function(x) if (is.numeric(x)) signif(x, 4) else if (is.list(x)) vapply(x, toString, "") else as.character(x))
  list(names = names(d), cols = unname(lapply(v, function(x) ifelse(is.na(x), "", format_value(x)))),
       numeric = unname(vapply(d, is.numeric, NA)), n = nrow(d))
}
format_value <- function(x) if (is.numeric(x)) vapply(x, function(v) format(v, digits = 4), "") else x

as_gtable <- function(p) if (inherits(p, "patchwork")) patchwork::patchworkGrob(p) else ggplot2::ggplotGrob(p)

draw_plot <- function(p, file, w, h, dpi) {
  grDevices::png(file, width = w, height = h, units = "in", res = dpi, type = "cairo", bg = "white")
  on.exit(grDevices::dev.off())
  g <- as_gtable(p)
  grid::grid.newpage()
  grid::grid.draw(g)
  list(layout = tryCatch(grob_layout(g, w, h), error = function(e) NULL),
       scales = tryCatch(plot_scales(p), error = function(e) NULL), points = count_points(g))
}

# Where each part of the plot is, as fractions of its width and height, so a
# click on the picture can be matched to a title, an axis, a legend or a panel.
grob_layout <- function(g, w, h) {
  size <- function(u, total, conv) {
    abs <- conv(u, "in", valueOnly = TRUE)
    nul <- vapply(seq_along(u), function(i) if (identical(as.character(grid::unitType(u[i])), "null")) as.numeric(u[i]) else 0, 0)
    list(abs = ifelse(nul > 0, 0, abs), null = nul, free = total - sum(ifelse(nul > 0, 0, abs)))
  }
  cw <- size(g$widths, w, grid::convertWidth); rh <- size(g$heights, h, grid::convertHeight)
  fw <- if (sum(cw$null)) cw$free / sum(cw$null) else 0
  fh <- if (sum(rh$null)) rh$free / sum(rh$null) else 0
  ox <- oy <- 0
  if (isTRUE(as.logical(g$respect)[1])) {
    f <- min(fw, fh)
    ox <- (cw$free - f * sum(cw$null)) / 2; oy <- (rh$free - f * sum(rh$null)) / 2
    fw <- fh <- f
  }
  X <- ox + c(0, cumsum(cw$abs + cw$null * fw)); Y <- oy + c(0, cumsum(rh$abs + rh$null * fh))
  l <- g$layout
  empty <- vapply(g$grobs, function(x) inherits(x, c("zeroGrob", "null")), NA)
  part <- sub("^(title|subtitle|caption|tag|panel|xlab|ylab|strip|guide-box|axis).*", "\\1", l$name)
  keep <- !empty & part %in% c("title", "subtitle", "caption", "tag", "panel", "xlab", "ylab", "strip", "guide-box", "axis")
  # patchwork numbers its panels: panel-1, xlab-b-1; facets are panel-1-2
  num <- suppressWarnings(as.integer(sub(".*-", "", l$name)))
  l <- data.frame(name = l$name, part = part, index = num,
                  x = X[l$l] / w, y = Y[l$t] / h, r = X[l$r + 1L] / w, b = Y[l$b + 1L] / h)[keep, ]
  l[l$r - l$x > 0.002 & l$b - l$y > 0.002, , drop = FALSE]
}

# The levels and colours that are drawn, for the colour controls.
plot_scales <- function(p) {
  one <- if (inherits(p, "patchwork")) p[[1]] else p
  b <- ggplot2::ggplot_build(one)
  for (a in c("fill", "colour")) {
    s <- b$plot$scales$get_scales(a)
    if (!is.null(s) && s$is_discrete()) {
      l <- s$get_limits()
      l <- l[!is.na(l)]
      v <- unname(s$map(l))
      if (length(l) && length(l) <= 60 && !inherits(s, "ScaleDiscreteIdentity"))
        return(list(aes = a, levels = as.character(l), colours = grDevices::rgb(t(grDevices::col2rgb(v)), maxColorValue = 255)))
    }
  }
  NULL
}

plot_labels <- function(p) {
  txt <- function(x) if (is.character(x) && length(x)) x[1] else NULL
  if (inherits(p, "patchwork")) {
    a <- p$patches$annotation
    pn <- lapply(seq_along(p), function(i) { l <- p[[i]]$labels; drop_null(list(title = txt(l$title), x = txt(l$x), y = txt(l$y))) })
    return(c(drop_null(list(title = txt(a$title), subtitle = txt(a$subtitle), caption = txt(a$caption))), list(panels = pn)))
  }
  l <- p$labels
  drop_null(list(title = txt(l$title), subtitle = txt(l$subtitle), caption = txt(l$caption), x = txt(l$x), y = txt(l$y)))
}

count_points <- function(g) {
  n <- 0
  walk <- function(x) {
    if (inherits(x, "points")) n <<- n + length(x$x)
    for (k in x$children) walk(k)
    for (k in x$grobs) walk(k)
  }
  walk(g)
  n
}

# ---- export -----------------------------------------------------------------

# Points drawn as an image inside a vector file. The image is made when the plot
# is drawn, because only then is the size of the panel known.
raster_points <- function(g, dpi) {
  walk <- function(x) {
    if (inherits(x, "points") && length(x$x) > 2000)
      return(grid::gTree(child = x, dpi = dpi, cl = "cy_raster_points"))
    if (length(x$children)) for (n in names(x$children)) x$children[[n]] <- walk(x$children[[n]])
    if (length(x$grobs)) x$grobs <- lapply(x$grobs, walk)
    x
  }
  walk(g)
}
makeContent.cy_raster_points <- function(x) {
  w <- grid::convertWidth(grid::unit(1, "npc"), "in", valueOnly = TRUE)
  h <- grid::convertHeight(grid::unit(1, "npc"), "in", valueOnly = TRUE)
  vp <- grid::current.viewport()
  cur <- grDevices::dev.cur()
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = w, height = h, units = "in", res = x$dpi, type = "cairo", bg = "transparent")
  grid::pushViewport(grid::viewport(xscale = vp$xscale, yscale = vp$yscale, gp = grid::get.gpar()))
  grid::grid.draw(x$child)
  grDevices::dev.off()
  grDevices::dev.set(cur)
  img <- png::readPNG(f, native = TRUE)
  unlink(f)
  grid::setChildren(x, grid::gList(grid::rasterGrob(img, width = 1, height = 1, interpolate = FALSE)))
}

# Writes the plot named `var` to `path`. Width and height in mm.
export_plot <- function(var, path, width, height, dpi = 300, points_as_image = NA) {
  p <- get(var, envir = globalenv())
  g <- NULL
  type <- tolower(tools::file_ext(path))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  w <- width / 25.4; h <- height / 25.4
  open <- switch(type,
    png = function() grDevices::png(path, w, h, units = "in", res = dpi, type = "cairo", bg = "white"),
    tiff = function() grDevices::tiff(path, w, h, units = "in", res = dpi, type = "cairo", compression = "lzw", bg = "white"),
    pdf = function() grDevices::cairo_pdf(path, w, h, bg = "white"),
    svg = function() svglite::svglite(path, w, h, bg = "white"),
    stop("Unknown file type: ", type))
  grDevices::pdf(NULL, w, h)
  g <- tryCatch(suppressMessages(suppressWarnings(as_gtable(p))), finally = grDevices::dev.off())
  vector <- type %in% c("pdf", "svg")
  if (vector && (isTRUE(points_as_image) || is.na(points_as_image) && count_points(g) > 20000)) g <- raster_points(g, dpi)
  open()
  tryCatch({ grid::grid.newpage(); grid::grid.draw(g) }, finally = grDevices::dev.off())
  list(status = "done", path = path, bytes = file.size(path))
}

export_table <- function(var, path) {
  p <- get(var, envir = globalenv())
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  one <- function(x) { d <- x$data; if (is.data.frame(d)) d else NULL }
  d <- if (inherits(p, "patchwork")) {
    l <- lapply(seq_along(p), function(i) {
      # a panel may keep its samples in a layer and its means in the plot
      q <- p[[i]]
      d <- c(list(one(q)), lapply(q$layers, one))
      d <- d[!vapply(d, is.null, NA)]
      if (length(d)) d[[which.max(vapply(d, nrow, 0L))]]
    })
    data.table::rbindlist(l[!vapply(l, is.null, NA)], fill = TRUE, use.names = TRUE)
  } else if (inherits(p, "ggplot")) one(p) else as.data.frame(p)
  if (is.null(d) || !nrow(d)) stop("This plot has no table behind it.")
  data.table::fwrite(d, path)
  list(status = "done", path = path)
}
