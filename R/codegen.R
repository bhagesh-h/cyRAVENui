# Settings to R code. The same settings always give the same code, and nothing
# here looks at the project: whatever the code needs is in the settings.
#
# Settings are a flat list with dotted names, for example
#   args.reference, style.title, colour.<level>, panel.<n>.y

# ---- quoting ----------------------------------------------------------------

q_str <- function(x) {
  x <- enc2utf8(as.character(x))
  out <- encodeString(x, quote = '"', na.encode = FALSE)
  # encodeString() writes what the locale cannot print as <U+....>
  bad <- !validUTF8(x) | grepl("<U\\+", out) & !grepl("<U\\+", x)
  if (any(bad)) out[bad] <- vapply(x[bad], function(s) paste(deparse(s), collapse = ""), "")
  out
}
q_num <- function(x) vapply(as.numeric(x), function(v) format(v, digits = 12, trim = TRUE), "")
q_name <- function(x) ifelse(make.names(x) == x, x, encodeString(x, quote = "`"))

# Any plain value as code.
lit <- function(x) {
  if (is.null(x)) return("NULL")
  nm <- names(x)
  v <- if (is.logical(x)) ifelse(is.na(x), "NA", ifelse(x, "TRUE", "FALSE"))
       else if (is.numeric(x)) q_num(x)
       else ifelse(is.na(x), "NA", q_str(x))
  if (length(nm)) v <- paste0(ifelse(nzchar(nm), paste0(q_str(nm), " = "), ""), v)
  if (length(v) == 1L && !length(nm)) return(unname(v))
  one <- paste0("c(", paste(v, collapse = ", "), ")")
  if (nchar(one) <= 78) one else wrap_args("c(", v, ")")
}

# head + arguments + tail, broken into lines of about 88 characters.
wrap_args <- function(head, args, tail = ")", indent = 2L, width = 88L) {
  one <- paste0(head, paste(args, collapse = ", "), tail)
  if (nchar(one) <= width && !any(grepl("\n", args))) return(one)
  pad <- strrep(" ", indent)
  lines <- character()
  cur <- pad
  for (i in seq_along(args)) {
    a <- gsub("\n", paste0("\n", pad), args[i])
    a <- paste0(a, if (i < length(args)) "," else "")
    if (nzchar(trimws(cur)) && nchar(cur) + nchar(sub("\n.*", "", a)) + 1L > width) {
      lines <- c(lines, cur); cur <- pad
    }
    cur <- if (nzchar(trimws(cur))) paste0(cur, " ", a) else paste0(cur, a)
    if (grepl("\n", a)) { lines <- c(lines, cur); cur <- pad }
  }
  if (nzchar(trimws(cur))) lines <- c(lines, cur)
  paste0(head, "\n", paste(lines, collapse = "\n"), tail)
}

fcall <- function(fun, args) {
  args <- drop_null(args)
  nm <- names(args) %||% rep("", length(args))
  a <- paste0(ifelse(nzchar(nm), paste0(nm, " = "), ""), unlist(args))
  wrap_args(paste0(fun, "("), a)
}

assign_to <- function(v, code) paste0(v, " <- ", code)
var_name <- function(id, prefix = "p") paste0(prefix, "_", slug(id, "_"))

# ---- settings helpers -------------------------------------------------------

has <- function(s, key) {
  v <- s[[key, exact = TRUE]]
  !is.null(v) && length(v) > 0 && !(length(v) == 1L && (is.na(v) || identical(v, "")))
}
sub_settings <- function(s, prefix) {
  k <- startsWith(names(s) %||% character(), prefix)
  out <- s[k]
  names(out) <- substring(names(out), nchar(prefix) + 1L)
  out
}
num <- function(s, key) if (has(s, key)) suppressWarnings(as.numeric(s[[key]])) else NULL

# ---- first and last chunks --------------------------------------------------

new_rmd <- function(title, results, samples, fcs = NULL) {
  p <- c(sprintf("  results: %s", q_str(results)), sprintf("  samples: %s", q_str(samples)),
         if (!is.null(fcs)) c(sprintf("  fcs: %s        # folder with the FCS files", q_str(fcs)),
                              "  rerun: false     # true runs cyRAVEN again when the file is knitted"))
  paste0(paste(c(
    "---", paste0("title: ", q_str(title)), "output: html_document", "params:", p, "---", "",
    "```{r setup, include=FALSE}",
    "library(cyRAVEN)", "library(ggplot2)", "library(patchwork)",
    "options(cyRAVEN.verbose = \"none\")",
    "```", "",
    "```{r versions}",
    "sessionInfo()",
    "```"), collapse = "\n"), "\n")
}

TABLES <- list(
  freq       = list(file = "04_populations/csv/population_frequencies.csv", label = "Population frequencies"),
  mfi        = list(file = "04_populations/csv/population_marker_mfi.csv", label = "Marker intensity per population"),
  functional = list(file = "04_populations/csv/functional_markers.csv", label = "Functional markers"),
  ratios     = list(file = "04_populations/csv/population_ratios.csv", label = "Population ratios"),
  thresholds = list(file = "02_gating/csv/thresholds_used.csv", label = "Cuts used"),
  budget     = list(file = "02_gating/csv/uncertainty_budget.csv", label = "Sources of uncertainty"),
  qc         = list(file = "03_qc/csv/staining_qc.csv", label = "Staining check per sample"),
  bins       = list(file = "01_input/csv/acquisition_qc_bins.csv", label = "Signal over acquisition time"),
  acq        = list(file = "01_input/csv/acquisition_qc.csv", label = "Acquisition check per sample"),
  cells      = list(file = "06_embedding/csv/cells_umap.csv", label = "Cells on the UMAP"),
  session    = list(file = "session_state.RData", label = "Saved session")
)

load_table_code <- function(t) {
  path <- sprintf("file.path(params$results, %s)", q_str(TABLES[[t]]$file))
  switch(t,
    cells = paste0("cells <- as.data.frame(data.table::fread(\n  ", path,
                   ",\n  colClasses = list(character = \"sample_id\")))"),
    session = paste0("session_env <- new.env()\nload(", path, ", envir = session_env)\n",
                     "session <- session_env$st"),
    fcall_keep(t, path))
}
fcall_keep <- function(t, path) paste0(
  t, " <- read.csv(", path, ",\n", strrep(" ", nchar(t) + 13L),
  "check.names = FALSE, colClasses = c(sample_id = \"character\"))")

gen_load <- function(s) {
  text_cols <- unique(c("sample_id"[!isTRUE(s$id_from_file)], s$donor))
  cc <- if (length(text_cols)) paste0(", colClasses = ", lit(stats::setNames(rep("character", length(text_cols)), text_cols)))
  named <- function(v, col) sprintf(
    "%s <- setNames(as.character(samples$%s), samples$sample_id)", v, q_name(col))
  c(paste0("samples <- read.csv(params$samples, check.names = FALSE", cc, ")"),
    if (isTRUE(s$id_from_file)) "samples$sample_id <- sub(\"[.]fcs$\", \"\", basename(samples$file), ignore.case = TRUE)",
    if (has(s, "group")) named("group  ", s$group)
      else "group   <- setNames(rep(\"All samples\", nrow(samples)), samples$sample_id)",
    if (has(s, "donor")) named("donor  ", s$donor)
      else "donor   <- setNames(samples$sample_id, samples$sample_id)",
    if (has(s, "visit")) named("visit  ", s$visit),
    vapply(s$tables %||% character(), load_table_code, ""))
}

gen_run <- function(s) {
  o <- sub_settings(s, "opt.")
  a <- c(list(dir = "params$fcs", samples = "params$samples",
              config = if (has(s, "config")) q_str(s$config), outdir = "params$results"),
         lapply(o, lit))
  paste0("# set rerun to true at the top of the file to run cyRAVEN again\n",
         fcall("run_cyraven", list(fcall("list", a))))
}

# ---- one value per donor ----------------------------------------------------

# Median of the samples of one donor in one group, as cyRAVEN does it.
donor_lines <- function(d, table, value, keys = "population", min_cells = NULL, key_code = NULL) {
  c(sprintf("# one value per donor and group: the median of the donor's samples"),
    sprintf("%s <- subset(%s, qc_status == \"pass\" & !is_control%s)", d, table,
            if (!is.null(min_cells)) paste0(" & n_cells >= ", min_cells) else ""),
    key_code,
    sprintf("%s$donor <- donor[%s$sample_id]", d, d),
    sprintf("%s$group <- group[%s$sample_id]", d, d),
    fcall_assign(d, "aggregate",
                 list(sprintf("%s ~ %s", if (length(value) > 1)
                        paste0("cbind(", paste(value, collapse = ", "), ")") else value,
                        paste(c("donor", "group", keys), collapse = " + ")),
                      d, "median")),
    sprintf("%s$sample_id <- paste(%s$donor, %s$group)", d, d, d),
    sprintf("group_of_donor <- tapply(%s$group, %s$sample_id, unique)", d, d))
}
fcall_assign <- function(v, fun, args) assign_to(v, fcall(fun, args))

NO_TEST <- "No test: a group comparison needs at least 3 donors in each of two groups."

# ---- style ------------------------------------------------------------------

TEXT_SIZES <- c(axis.text = .8, axis.title = 1, strip.text = .9, legend.text = .8,
                legend.title = .9, plot.title = 1.2, plot.subtitle = .9, plot.caption = .7,
                axis.title.y = 1, axis.text.y = .8, plot.tag = 1.1)

# What the style controls add to the plot `v`. `multi` is TRUE for a figure made
# of several plots, where `&` reaches all of them.
gen_style <- function(v, s, multi = FALSE, text = DEFAULT_TEXT) {
  st <- sub_settings(s, "style.")
  op <- if (multi) " & " else " + "
  add <- character()
  out <- character()

  lab <- st[intersect(names(st), c("title", "subtitle", "caption"))]
  if (length(lab)) {
    a <- lapply(lab, function(x) if (identical(x, "")) "NULL" else lit(x))
    out <- c(out, assign_to(v, paste0(v, " + ", fcall(if (multi) "plot_annotation" else "labs", a))))
  }
  if (!multi) {
    ax <- st[intersect(names(st), c("x", "y", "legend_title"))]
    if (length(ax)) {
      a <- lapply(ax, function(x) if (identical(x, "")) "NULL" else lit(x))
      if ("legend_title" %in% names(a)) {
        aes <- st$colour_aes %||% "colour"
        names(a)[names(a) == "legend_title"] <- aes
      }
      add <- c(add, fcall("labs", a))
    }
  }

  cols <- sub_settings(s, "colour.")
  if (length(cols)) {
    vals <- unlist(cols)
    add <- c(add, fcall(sprintf("scale_%s_manual", st$colour_aes %||% "colour"),
                        list(values = lit(vals), name = if (multi) "NULL",
                             na.value = if (!multi) "\"grey80\"")))
  }
  lim <- function(a) {
    r <- c(num(st, paste0(a, "min")) %||% NA, num(st, paste0(a, "max")) %||% NA)
    if (all(is.na(r))) NULL else lit(r)
  }
  if (has(st, "yscale") && st$yscale %in% c("log10", "sqrt", "reverse"))
    add <- c(add, sprintf("scale_y_%s()", st$yscale))
  if (!is.null(lim("x")) || !is.null(lim("y")))
    add <- c(add, fcall("coord_cartesian", list(xlim = lim("x"), ylim = lim("y"))))

  th <- list()
  size <- num(st, "size")
  if (has(st, "font") || !is.null(size))
    th$text <- fcall("element_text", list(size = if (!is.null(size)) q_num(size),
                                          family = if (has(st, "font")) q_str(st$font)))
  if (!is.null(size)) for (e in text)
    th[[e]] <- sprintf("element_text(size = %s)", q_num(round(size * TEXT_SIZES[[e]], 1)))
  if (has(st, "legend")) th$legend.position <- q_str(st$legend)
  if (has(st, "grid")) {
    if (st$grid == "none") th$panel.grid <- "element_blank()"
    if (st$grid == "major") th$panel.grid.major <- "element_line(colour = \"grey88\", linewidth = 0.3)"
    if (st$grid == "y") th$panel.grid.major.x <- "element_blank()"
  }
  if (has(st, "xangle") && st$xangle != "0") {
    a <- as.numeric(st$xangle)
    th$axis.text.x <- sprintf("element_text(angle = %s, hjust = 1, vjust = %s)", q_num(a),
                              if (a == 90) "0.5" else "1")
  }
  if (length(th)) add <- c(add, fcall("theme", th))
  if (length(add)) out <- c(out, assign_to(v, paste(c(v, add), collapse = paste0(sub(" $", "", op), "\n  "))))

  if (multi && !is.null(st$letters))
    out <- c(out, sprintf("%s <- %s + plot_annotation(tag_levels = %s)", v, v,
                          if (isTRUE(st$letters)) "\"A\"" else "list(rep(\"\", length(" %+% v %+% ")))"))

  # single panels of a figure
  pn <- sub_settings(s, "panel.")
  for (k in unique(sub("[.].*", "", names(pn)))) {
    p <- sub_settings(pn, paste0(k, "."))
    a <- lapply(p[intersect(names(p), c("title", "x", "y"))],
                function(x) if (identical(x, "")) "NULL" else lit(x))
    add <- c(if (length(a)) fcall("labs", a),
             if (has(p, "ymin") || has(p, "ymax"))
               sprintf("coord_cartesian(ylim = %s)", lit(c(num(p, "ymin") %||% NA, num(p, "ymax") %||% NA))))
    if (length(add)) out <- c(out, sprintf("%s[[%s]] <- %s[[%s]] + %s", v, k, v, k, paste(add, collapse = " + ")))
  }

  pt <- c(if (has(st, "point_size")) paste0("size = ", q_num(num(st, "point_size"))),
          if (has(st, "point_alpha")) paste0("alpha = ", q_num(num(st, "point_alpha"))))
  if (length(pt)) {
    set <- sprintf("if (inherits(layer$geom, \"GeomPoint\"))\n    layer$aes_params <- modifyList(layer$aes_params, list(%s))",
                   paste(pt, collapse = ", "))
    out <- c(out, if (multi) paste0("for (i in seq_along(", v, ")) for (layer in ", v, "[[i]]$layers)\n  ", set)
                  else paste0("for (layer in ", v, "$layers)\n  ", set))
  }
  out
}
`%+%` <- function(a, b) paste0(a, b)

# ---- new plots --------------------------------------------------------------

PLOT_TYPES <- c("Box with points" = "box", "Violin" = "violin", "Bar (mean)" = "bar",
                "Stacked bar" = "stack", "Scatter" = "scatter", "Line over time" = "line",
                "Histogram" = "hist", "Density" = "density", "Heatmap" = "heat",
                "Dot plot" = "dot", "Paired lines" = "paired", "Volcano" = "volcano")

gen_new <- function(id, s) {
  v <- var_name(id)
  t <- s$table
  d <- var_name(id, "d")
  num_y <- !s$type %in% c("hist", "density")
  x <- q_name(s$x %||% "")
  y <- if (has(s, "y")) q_name(s$y)
  col <- if (has(s, "colour_by")) q_name(s$colour_by)
  prep <- c(
    assign_to(d, if (isTRUE(s$passed)) sprintf("subset(%s, qc_status == \"pass\" & !is_control)", t) else t),
    # columns of the sample sheet that the table does not have
    if (length(s$join)) fcall_assign(d, "merge",
      list(d, sprintf("samples[, %s]", lit(unique(c("sample_id", s$join)))), by = "\"sample_id\"", all.x = "TRUE")),
    if (has(s, "keep_col") && length(s$keep)) sprintf("%s <- %s[%s$%s %%in%% %s, ]", d, d, d, q_name(s$keep_col), lit(as.character(s$keep))),
    if (length(s$order) && has(s, "x")) sprintf("%s$%s <- factor(%s$%s, levels = %s)", d, x, d, x, lit(as.character(s$order))))
  a <- function(...) { z <- drop_null(list(...)); paste0("aes(", paste0(names(z), " = ", unlist(z), collapse = ", "), ")") }
  many <- isTRUE(s$big)
  xf <- if (isTRUE(s$x_discrete)) sprintf("factor(%s)", x) else x
  g <- switch(s$type,
    box = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = y, colour = col)),
            "geom_boxplot(outlier.shape = NA, linewidth = 0.4)",
            if (!many) (if (is.null(col) || identical(col, x)) "geom_point(position = position_jitter(width = 0.15, height = 0, seed = 1), size = 1.3)"
                        else "geom_point(position = position_jitterdodge(jitter.width = 0.15, seed = 1), size = 1.3)")),
    violin = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = y, fill = col)),
               "geom_violin(scale = \"width\", linewidth = 0.3, alpha = 0.8)",
               "stat_summary(fun = median, geom = \"point\", size = 1.6, position = position_dodge(0.9))"),
    bar = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = y, fill = col)),
            "stat_summary(fun = mean, geom = \"col\", position = position_dodge(0.9), width = 0.8)",
            "stat_summary(fun = mean, fun.min = function(v) mean(v) - sd(v), fun.max = function(v) mean(v) + sd(v),\n               geom = \"errorbar\", position = position_dodge(0.9), width = 0.25)"),
    stack = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = y, fill = col)),
              if (isTRUE(s$fill100)) "geom_col(position = \"fill\")" else "geom_col()"),
    scatter = c(sprintf("ggplot(%s, %s)", d, a(x = x, y = y, colour = col)),
                if (many) "geom_point(size = 0.3, alpha = 0.5, stroke = 0)" else "geom_point(size = 1.6, alpha = 0.8)",
                if (isTRUE(s$trend)) "geom_smooth(method = \"lm\", formula = y ~ x, linewidth = 0.6)"),
    line = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = y, colour = col, group = if (has(s, "line_by")) q_name(s$line_by) else col %||% "1")),
             if (has(s, "line_by")) c("geom_line(linewidth = 0.4)", "geom_point(size = 1.4)")
             else c("stat_summary(fun = mean, geom = \"line\")", "stat_summary(fun = mean, geom = \"point\", size = 1.6)")),
    hist = c(sprintf("ggplot(%s, %s)", d, a(x = x, fill = col)),
             sprintf("geom_histogram(bins = %s, position = \"identity\", alpha = 0.6)", q_num(num(s, "bins") %||% 40))),
    density = c(sprintf("ggplot(%s, %s)", d, a(x = x, colour = col, fill = col)), "geom_density(alpha = 0.25)"),
    heat = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = col %||% "1", fill = y)),
             "stat_summary_2d(aes(z = " %+% (y %||% "1") %+% "), fun = median, colour = \"white\")"),
    dot = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = col %||% "1", colour = y, size = if (has(s, "size_by")) q_name(s$size_by) else y)),
            "geom_point()", "scale_size_area(max_size = 7)", "scale_colour_viridis_c()"),
    paired = c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = y, group = q_name(s$line_by %||% "sample_id"))),
               "geom_line(colour = \"grey65\", linewidth = 0.4)",
               sprintf("geom_point(%ssize = 1.6)", if (!is.null(col)) paste0("aes(colour = ", col, "), ") else "")),
    volcano = c(sprintf("ggplot(%s, %s)", d, a(x = x, y = sprintf("-log10(%s)", y), colour = col)),
                "geom_hline(yintercept = -log10(0.05), linetype = 2, colour = \"grey60\")",
                "geom_vline(xintercept = 0, colour = \"grey80\")", "geom_point(size = 1.8)"))
  if (s$type == "stack") {
    # one piece per pair, the mean of its rows
    keys <- unique(c(s$x, s$colour_by, s$facet)); keys <- keys[nzchar(keys)]
    prep <- c(prep, fcall_assign(d, "aggregate",
      list(sprintf("%s ~ %s", y, paste(q_name(keys), collapse = " + ")), d, "mean")))
  }
  if (s$type %in% c("heat", "dot")) {
    # one tile or dot per pair, the median of its rows
    keys <- unique(c(s$x, s$colour_by, s$facet)); keys <- keys[nzchar(keys)]
    vals <- unique(c(y, if (s$type == "dot" && has(s, "size_by")) q_name(s$size_by)))
    prep <- c(prep, fcall_assign(d, "aggregate",
      list(sprintf("%s ~ %s", if (length(vals) > 1) paste0("cbind(", paste(vals, collapse = ", "), ")") else vals,
                   paste(q_name(keys), collapse = " + ")), d, "median")))
  }
  if (s$type == "heat") {
    g <- c(sprintf("ggplot(%s, %s)", d, a(x = xf, y = col %||% "1", fill = y)),
           "geom_tile(colour = \"white\", linewidth = 0.3)", "scale_fill_viridis_c()")
  }
  if (has(s, "facet")) g <- c(g, sprintf("facet_wrap(vars(%s)%s)", q_name(s$facet),
                                         if (isTRUE(s$free)) ", scales = \"free_y\"" else ""))
  if (isTRUE(s$flip)) g <- c(g, "coord_flip()")
  discrete <- isTRUE(s$colour_discrete) && !s$type %in% c("heat", "dot")
  if (discrete && length(s$colours)) {
    aes <- if (s$type %in% c("violin", "bar", "stack", "hist")) "fill" else "colour"
    pal <- fcall(sprintf("scale_%s_manual", aes), list(values = lit(unlist(s$colours))))
    if (s$type == "density") pal <- c(pal, sub("scale_colour", "scale_fill", pal))
    if (!length(sub_settings(s, "colour."))) g <- c(g, pal)
  }
  name <- function(k) if (has(s, k)) q_str(column_label(s[[k]]))
  fill <- s$type %in% c("violin", "bar", "stack", "hist", "density")
  g <- c(g, fcall("labs", switch(s$type,
      heat = list(x = name("x"), y = name("colour_by"), fill = name("y")),
      dot = list(x = name("x"), y = name("colour_by"), colour = name("y"), size = name("size_by")),
      hist = , density = list(x = name("x"), fill = name("colour_by"), colour = if (s$type == "density") name("colour_by")),
      volcano = list(x = name("x"), y = q_str(paste0("-log10(", s$y, ")")), colour = name("colour_by")),
      c(list(x = name("x"), y = name("y")), stats::setNames(list(name("colour_by")), if (fill) "fill" else "colour")))),
    "theme_cyto()", if (isTRUE(s$x_long)) "theme(axis.text.x = element_text(angle = 40, hjust = 1))")
  c(prep, assign_to(v, paste(g, collapse = " +\n  ")), gen_style(v, s), v)
}

COLUMN_LABELS <- c(pct_of_cd45_pos = "% of CD45+", population = "Population", population_label = "Population",
  sample_id = "Sample", patient_id = "Donor", cohort = "Group", visit = "Visit", timepoint = "Timepoint",
  count = "Cells counted", n_cells = "Cells", cells_per_ul = "Cells per \u00b5L", marker = "Marker",
  median_asinh = "Median intensity (transformed)", mfi = "Median intensity", pct_positive = "% positive",
  value = "Ratio", threshold = "Cut", umap_1 = "UMAP 1", umap_2 = "UMAP 2")
column_label <- function(x) if (x %in% names(COLUMN_LABELS)) COLUMN_LABELS[[x]] else gsub("_", " ", x)

# ---- cell maps --------------------------------------------------------------

gen_map <- function(id, s) {
  v <- var_name(id); d <- var_name(id, "d")
  x <- q_name(s$x); y <- q_name(s$y)
  by <- q_name(s$by)
  prep <- assign_to(d, "cells")
  if (length(s$hidden))
    prep <- c(prep, sprintf("%s <- %s[!%s$%s %%in%% %s, ]", d, d, d, by, lit(as.character(s$hidden))))
  if (isTRUE(s$numeric)) prep <- c(prep, "# brightest cells last, so they are not covered",
                                   sprintf("%s <- %s[order(%s$%s), ]", d, d, d, by))
  g <- c(sprintf("ggplot(%s, aes(%s, %s, colour = %s))", d, x, y,
                 if (isTRUE(s$numeric)) by else sprintf("factor(%s)", by)),
         sprintf("geom_point(size = %s, alpha = %s, stroke = 0)", q_num(num(s, "point") %||% .3),
                 q_num(num(s, "alpha") %||% .7)))
  if (isTRUE(s$numeric)) {
    g <- c(g, fcall("scale_colour_viridis_c", list(option = q_str(s$palette %||% "D"),
           limits = lit(as.numeric(s$range)), oob = "scales::squish", name = q_str(s$by))))
  } else {
    keep <- unlist(s$colours)
    keep <- keep[!names(keep) %in% s$hidden]
    g <- c(g, fcall("scale_colour_manual", list(values = lit(keep), name = "NULL")),
           "guides(colour = guide_legend(override.aes = list(size = 2.5, alpha = 1)))")
  }
  if (has(s, "split")) g <- c(g, sprintf("facet_wrap(vars(%s))", q_name(s$split)))
  lim <- if (length(s$xlim) == 2) list(xlim = lit(signif(as.numeric(s$xlim), 6)),
                                       ylim = lit(signif(as.numeric(s$ylim), 6)))
  g <- c(g, if (isTRUE(s$equal)) fcall("coord_equal", lim) else if (length(lim)) fcall("coord_cartesian", lim),
         fcall("labs", list(x = q_str(axis_label(s$x)), y = q_str(axis_label(s$y)))),
         "theme_cyto()")
  c(prep, assign_to(v, paste(g, collapse = " +\n  ")), gen_style(v, s), v)
}
axis_label <- function(x) if (x %in% c("umap_1", "umap_2")) COLUMN_LABELS[[x]] else x

gen_select <- function(id, s) {
  m <- matrix(signif(as.numeric(unlist(s$outline)), 6), ncol = 2, byrow = TRUE)
  xs <- paste(q_num(m[, 1]), collapse = ", "); ys <- paste(q_num(m[, 2]), collapse = ", ")
  c(sprintf("# cells inside the outline drawn on %s and %s", s$x, s$y),
    "outline <- cbind(",
    paste0("  ", wrap_args("c(", strsplit(xs, ", ")[[1]], "),", 4L)),
    paste0("  ", wrap_args("c(", strsplit(ys, ", ")[[1]], "))", 4L)),
    sprintf("colnames(outline) <- %s", lit(c(s$x, s$y))),
    fcall_assign("gate", "flowCore::polygonGate", list(filterId = q_str(s$name), .gate = "outline")),
    "inside <- flowCore::filter(flowCore::flowFrame(as.matrix(cells[, colnames(outline)])), gate)",
    sprintf("cells$%s <- ifelse(inside@subSet, %s, \"other cells\")", q_name(s$column), q_str(s$name)),
    "",
    sprintf("%s <- aggregate(inside@subSet, cells[%s], function(i) c(sum(i), 100 * mean(i)))",
            var_name(id, "n"), lit(unique(c("sample_id", s$count_by)))),
    sprintf("%s <- do.call(data.frame, %s)", var_name(id, "n"), var_name(id, "n")),
    sprintf("names(%s) <- %s", var_name(id, "n"), lit(c(unique(c("sample_id", s$count_by)), "cells", "percent"))),
    var_name(id, "n"))
}

# ---- figure page ------------------------------------------------------------

gen_page <- function(id, s) {
  v <- var_name(id, "fig")
  it <- s$items
  if (!length(it)) return("# add plots to the page")
  plots <- vapply(it, function(i) sprintf("wrap_elements(full = %s)", i$var), "")
  areas <- vapply(it, function(i) sprintf("area(%d, %d, %d, %d)", as.integer(i$t), as.integer(i$l),
                                          as.integer(i$b), as.integer(i$r)), "")
  c(paste0(v, " <- wrap_plots(\n  ", paste(plots, collapse = ",\n  "), ",\n  design = c(",
           paste(areas, collapse = ",\n             "), "))"),
    if (has(s, "letters") && s$letters != "none") sprintf(
      "%s <- %s +\n  plot_annotation(tag_levels = %s) &\n  theme(plot.tag = element_text(size = %s, face = \"bold\"))",
      v, v, q_str(s$letters), q_num(num(s, "letter_size") %||% 12)),
    v)
}

# ---- all kinds --------------------------------------------------------------

gen_code <- function(id, kind, s) {
  out <- switch(kind,
    load = gen_load(s), run = gen_run(s), plot = gen_plot(id, s), new = gen_new(id, s),
    map = gen_map(id, s), select = gen_select(id, s), stats = gen_stats(id, s),
    page = gen_page(id, s), stop("unknown kind of step: ", kind))
  paste(out, collapse = "\n")
}

# Size of the figure in inches, as chunk options.
gen_options <- function(kind, s) {
  o <- list()
  if (kind == "run") return(list(eval = quote(params$rerun)))
  if (has(s, "width")) o$fig.width <- round(as.numeric(s$width) / 25.4, 2)
  if (has(s, "height")) o$fig.height <- round(as.numeric(s$height) / 25.4, 2)
  o
}
