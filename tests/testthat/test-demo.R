# Every plot, statistic and map on the demo results, in the GUI's worker.
run_all <- function(d, ids) for (id in ids) {
  ch <- d$p$chunk(id)
  r <- ns$worker_eval(ns$code_of(ch), tempfile(fileext = ".png"), list(width = 8, height = 6, dpi = 50))
  expect_equal(r$status, "done", info = paste(id, r$error, ns$code_of(ch), sep = "\n"))
  results[[id]] <<- r
}
results <- list()
plot_settings <- function(id, scan) {
  s <- list(plot = id)
  k <- vapply(ns$CATALOG[[id]]$controls, `[[`, "", "key")
  if ("args.reference" %in% k) s$args.reference <- "GvHD grade 3"
  if ("args.tests" %in% k) s$args.tests <- TRUE
  s$args.markers <- scan$markers; s$args.marker <- "CD33"; s$args.group_col <- "cohort"
  if (id %in% c("gating_qc", "recon_diagnostics")) s$args.samples <- scan$passed[1:2]
  s
}
test_that("everything the screens can add runs on the demo", {
  need_demo()
  d <- demo_project(); old <- setwd(d$p$dir); on.exit(setwd(old))
  assign("params", d$p$params(), globalenv())
  ids <- names(Filter(function(e) !is.null(e$make), ns$CATALOG))
  for (i in ids) d$p$add_step("plot", i, c(plot_settings(i, d$scan), list(style.title = "A \"title\"", style.size = 11)), save = FALSE)
  for (q in names(ns$QUESTIONS)) d$p$add_step("stats", paste0("stats-", q), list(question = q), save = FALSE)
  d$p$add_step("stats", "stats-visits", list(question = "paired", args.reference = "visit2", args.visits = c("visit2", "visit3")), save = FALSE)
  pops <- d$scan$populations
  cols <- as.list(stats::setNames(grDevices::hcl.colors(7), c(pops, "Several definitions", "Other CD45+")))
  d$p$add_step("map", "map-pop", list(x = "umap_1", y = "umap_2", by = "population_label", colours = cols, hidden = I("Lymphocytes"), split = "cohort", xlim = c(-10, 10), ylim = c(-12, 9)), save = FALSE)
  d$p$add_step("map", "map-marker", list(x = "CD14", y = "CD33", by = "CD15", numeric = TRUE, range = c(0, 7)), save = FALSE)
  d$p$add_step("select", "right", list(x = "umap_1", y = "umap_2", outline = c(0, -30, 40, -30, 40, 40, 0, 40), name = "right side", column = "right_side", count_by = "cohort"), save = FALSE)
  base <- list(table = "freq", x = "population", y = "pct_of_cd45_pos", passed = TRUE, x_discrete = TRUE, colour_by = "cohort", join = I(c("cohort", "patient_id", "visit")), colour_discrete = TRUE, facet = "")
  for (t in unname(ns$PLOT_TYPES)) {
    s <- c(list(type = t), base)
    if (t == "scatter") { s$x <- "count"; s$x_discrete <- FALSE; s$trend <- TRUE }
    if (t %in% c("hist", "density")) { s$x <- "pct_of_cd45_pos"; s$x_discrete <- FALSE; s$facet <- "population" }
    if (t %in% c("line", "paired")) { s$x <- "visit"; s$facet <- "population"; s$line_by <- "patient_id" }
    if (t == "volcano") { s$x <- "pct_of_cd45_pos"; s$y <- "u_total_pct_points"; s$x_discrete <- FALSE }
    d$p$add_step("new", paste0("new-", t), s, save = FALSE)
  }
  d$p$add_step("page", "figure-1", list(letters = "A", items = list(
    list(var = "p_group_comparison", t = 1, l = 1, b = 4, r = 12), list(var = "p_map_pop", t = 5, l = 1, b = 8, r = 6))), save = FALSE)
  d$p$save()
  run_all(d, d$p$ids())
  pictures <- setdiff(d$p$ids(), c("setup", "load", "right", "versions"))
  for (i in pictures) expect_true(!is.null(results[[i]]$file), info = i)
  # one donor has grade 1, so no group test is possible, and that is said
  expect_match(paste(results[["stats-abundance"]]$notes, collapse = " "), "No test")
  expect_length(grep("No test", results[["stats-visits"]]$notes), 0)
  expect_equal(results[["right"]]$tables[[1]]$names, c("sample_id", "cohort", "cells", "percent"))
  for (f in c("png", "tiff", "pdf", "svg")) {
    r <- ns$export_plot("p_map_pop", file.path(tempdir(), paste0("x.", f)), 85, 70, 300)
    expect_gt(r$bytes, 1000); expect_lt(r$bytes, 4e6)
  }
  expect_equal(ns$export_table("p_group_comparison", file.path(tempdir(), "x.csv"))$status, "done")
  out <- Sys.getenv("CYRAVENUI_OUT")
  if (nzchar(out)) {
    file.copy(d$p$file, file.path(out, "analysis.Rmd"), overwrite = TRUE)
    for (i in pictures) file.copy(results[[i]]$file, file.path(out, paste0(i, ".png")), overwrite = TRUE)
  }
})
test_that("the quality summary finds what cyRAVEN reported", {
  need_demo()
  q <- ns$quality_summary(file.path(demo_dir, "results"))
  expect_equal(q$samples$n, 9); expect_equal(q$samples$of, 35)
  expect_gt(q$unstable$n, 0)
})
