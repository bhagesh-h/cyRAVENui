# The demo project: CYRAVENUI_DEMO is a folder with samples.csv and results/.
ns <- asNamespace("cyRAVENui")
demo_dir <- Sys.getenv("CYRAVENUI_DEMO", "/demo")
need_demo <- function() skip_if_not(dir.exists(file.path(demo_dir, "results")), "no demo results")
rmd <- function(...) paste0(paste(c(...), collapse = "\n"), "\n")

demo_project <- function() {
  d <- tempfile("project"); dir.create(d)
  file.symlink(file.path(demo_dir, "results"), file.path(d, "results"))
  file.copy(file.path(demo_dir, c("samples.csv", "panel.yaml")), d)
  p <- ns$Project$new(d)
  p$blocks <- ns$parse_rmd(ns$new_rmd("Demo", "results", "samples.csv"))
  scan <- ns$scan_results(file.path(d, "results"), file.path(d, "samples.csv"))
  p$add_step("load", "load", list(group = "cohort", donor = "patient_id", visit = "visit", tables = I(scan$tables)), after = "setup")
  list(p = p, scan = scan)
}
