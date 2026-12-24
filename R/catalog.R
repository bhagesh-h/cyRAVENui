# The plots of cyRAVEN: which function draws them, what it needs, what it returns
# and which controls it has.
#
# returns: how the result is used, since not every function returns the plot
#   plot    the ggplot or patchwork object itself
#   table   a table; the chunk draws the figure with ggplot2
#   files   file names; the chunk draws the figure with ggplot2
#   list    a list of plots; one part is used
# Entries without `make` are not offered, and `why` says what is missing.

# Text a size change reaches. A figure that hides an axis leaves it out, because
# giving a hidden element a size would show it again.
DEFAULT_TEXT <- c("axis.text", "axis.title", "strip.text", "legend.text", "legend.title",
                  "plot.title", "plot.subtitle", "plot.caption")
LAB <- c(freq = "Frequencies", marker = "Markers", gate = "Gates and quality", umap = "UMAP")
OUTFILE <- "tempfile(fileext = \".png\")"

fig_args <- function(...) c(list(...), list(dpi = "50"))   # its own file is not used
opt <- function(s, k, f = lit) if (has(s, k)) f(s[[k]])
int <- function(x) q_num(round(as.numeric(x)))

# The table of a step, limited to one marker panel if the run has several.
panel_lines <- function(s, t) {
  if (!has(s, "args.panel")) return(list(var = t, code = NULL))
  list(var = "d_panel", code = sprintf("d_panel <- %s[%s$panel == %s, ]", t, t, q_str(s$args.panel)))
}

test_lines <- function(s, t, value, keys = "population", min_cells = NULL, key_code = NULL) {
  c(donor_lines("d", t, value, keys, min_cells, key_code),
    fcall_assign("tests", "stats_group_comparison",
                 list("d", "group_of_donor", reference = opt(s, "args.reference"), value_col = q_str(value))))
}

group_fig <- function(fun, table, value, more = NULL, key_code = NULL) function(v, s) {
  p <- panel_lines(s, table)
  test <- isTRUE(s$args.tests)
  c(p$code,
    if (test) test_lines(s, p$var, value, key_code = key_code),
    fcall_assign(v, fun, c(fig_args(p$var, OUTFILE, group_of = "group", stats = if (test) "tests",
      reference = opt(s, "args.reference"), p_source = if (test) opt(s, "args.p_source"),
      ncol = opt(s, "args.ncol", int)), if (!is.null(more)) more(s))))
}

C_REF <- list(key = "args.reference", label = "Reference group", type = "select", from = "groups")
C_NCOL <- list(key = "args.ncol", label = "Plots per row", type = "number", min = 1, max = 12)
C_TEST <- list(key = "args.tests", label = "Show p values (one value per donor)", type = "check")
C_PSRC <- list(key = "args.p_source", label = "p values", type = "select",
               choices = c("Not adjusted" = "raw", "Adjusted (BH)" = "BH"))
C_MARK <- list(key = "args.markers", label = "Markers", type = "multi", from = "markers")
C_GCOL <- list(key = "args.group_col", label = "Groups", type = "select", from = "cell_columns")
TXT_GRID <- c("axis.text.y", "axis.title.y", "legend.text", "plot.title", "plot.subtitle",
              "plot.caption", "plot.tag")
TXT_MAP <- c("legend.text", "legend.title", "plot.title", "plot.subtitle", "plot.caption")

heat_code <- function(v, d, x, y, fill, scale, title, legend, note = NULL, label = NULL) c(
  assign_to(v, paste(c(
    sprintf("ggplot(%s, aes(%s, %s, fill = %s))", d, x, y, fill),
    "geom_tile(colour = \"white\", linewidth = 0.3)", label, scale,
    fcall("labs", list(x = "NULL", y = "NULL", fill = q_str(legend), title = q_str(title), caption = note)),
    "theme_cyto()",
    "theme(panel.grid = element_blank(), plot.title.position = \"plot\",\n        plot.caption.position = \"plot\", plot.caption = element_text(hjust = 0),\n        axis.text.x = element_text(angle = 45, hjust = 1))"),
    collapse = " +\n  ")))

CATALOG <- list(
  group_comparison = list(
    fun = "fig_group_comparison", label = "Population frequency by group", section = "freq",
    needs = "freq", returns = "plot", multi = TRUE, text = TXT_GRID,
    file = "08_statistics/png/group_comparison.png",
    controls = list(C_REF, C_TEST, C_PSRC, C_NCOL,
      list(key = "args.measure", label = "Values", type = "select",
           choices = c("Percent of CD45+" = "frequency", "Cells per \u00b5L if known" = "absolute")),
      list(key = "args.panel_order", label = "Order of the plots", type = "select",
           choices = c("Most frequent first" = "abundance", "By name" = "name"))),
    make = group_fig("fig_group_comparison", "freq", "pct_of_cd45_pos", function(s) list(
      measure = opt(s, "args.measure"), panel_order = opt(s, "args.panel_order")))),
  population_frequencies = list(
    fun = "fig_population_frequencies", label = "Population frequency, all samples", section = "freq",
    needs = "freq", returns = "plot", multi = TRUE, text = TXT_GRID,
    file = "04_populations/png/population_frequencies.png", controls = list(),
    make = function(v, s) { p <- panel_lines(s, "freq")
      c(p$code, fcall_assign(v, "fig_population_frequencies", fig_args(p$var, OUTFILE))) }),
  population_ratios = list(
    fun = "fig_population_ratios", label = "Population ratios by group", section = "freq",
    needs = "ratios", returns = "plot", multi = TRUE, text = TXT_GRID,
    file = "04_populations/png/population_ratios.png", controls = list(C_REF, C_NCOL),
    make = group_fig("fig_population_ratios", "ratios", "value")),
  group_volcano = list(
    fun = "fig_group_volcano", label = "Differences between groups, all populations", section = "freq",
    needs = "freq", returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "08_statistics/png/group_differences.png",
    controls = list(C_REF, C_PSRC,
      list(key = "args.effect", label = "Effect", type = "select",
           choices = c("Cliff's delta" = "cliff", "Fold change (log2)" = "log2fc")),
      list(key = "args.label_n", label = "Named populations", type = "number", min = 0, max = 50)),
    make = function(v, s) { p <- panel_lines(s, "freq")
      c(p$code, test_lines(s, p$var, "pct_of_cd45_pos"),
        sprintf("%s <- if (is.null(tests)) {", v),
        sprintf("  ggplot() + theme_void() +\n    annotate(\"text\", x = 0, y = 0, label = %s)", q_str(NO_TEST)), "} else {",
        paste0("  ", gsub("\n", "\n  ", fcall("fig_group_volcano", fig_args("tests", OUTFILE,
          effect = opt(s, "args.effect"), p_source = opt(s, "args.p_source"),
          label_n = opt(s, "args.label_n", int))))), "}") }),
  populations_by_batch = list(
    fun = "fig_populations_by_batch", label = "Population frequency by visit or batch", section = "freq",
    needs = "freq", returns = "plot", multi = FALSE, text = DEFAULT_TEXT, requires = "visit",
    file = "03_qc/png/populations_by_batch.png", controls = list(C_NCOL),
    make = function(v, s) fcall_assign(v, "fig_populations_by_batch",
      fig_args("freq", "visit", OUTFILE, ncol = opt(s, "args.ncol", int)))),
  cohort_confusion = list(
    fun = "fig_cohort_confusion", label = "Share of each population per group", section = "freq",
    needs = "cells", returns = "table", multi = FALSE, text = DEFAULT_TEXT,
    file = "04_populations/png/cohort_composition_heatmap.png", controls = list(C_GCOL),
    make = function(v, s) c(
      fcall_assign("shares", "fig_cohort_confusion", fig_args("cells", OUTFILE, group_col = opt(s, "args.group_col"))),
      heat_code(v, "shares", "group", "population", "pct",
        "scale_fill_viridis_c(option = fcs_colors()$count_viridis, limits = c(0, 100))",
        "Share of each population per group", "% of\npopulation",
        q_str("Every group is scaled to the same number of cells.\nDescriptive, no test: the cells of all samples of a group are pooled."),
        "geom_text(aes(label = sprintf(\"%.0f\", pct), colour = pct > 60), size = 2.6,\n            fontface = \"bold\", show.legend = FALSE) +\n  scale_colour_manual(values = c(\"white\", \"black\"))"))),

  functional_markers = list(
    fun = "fig_functional_markers", label = "Functional markers by group", section = "marker",
    needs = "functional", returns = "plot", multi = TRUE, text = TXT_GRID,
    file = "04_populations/png/functional_markers.png", controls = list(C_REF, C_TEST, C_PSRC, C_NCOL),
    make = group_fig("fig_functional_markers", "functional", "pct_positive",
      key_code = "d$population <- paste0(d$block, \": \", d$population, \", \", d$marker)")),
  marker_state = list(
    fun = "fig_marker_state", label = "Marker-positive cells per population", section = "marker",
    needs = "mfi", returns = "plot", multi = TRUE, text = TXT_GRID,
    file = "04_populations/png/marker_state.png",
    controls = list(C_REF, C_NCOL,
      list(key = "args.min_cells", label = "Fewest cells per sample", type = "number", min = 1, max = 1000)),
    make = group_fig("fig_marker_state", "mfi", "pct_positive",
                     function(s) list(min_cells = opt(s, "args.min_cells", int)))),
  population_marker_heatmap = list(
    fun = "fig_population_marker_heatmap", label = "Marker intensity per population", section = "marker",
    needs = "mfi", returns = "table", multi = FALSE, text = DEFAULT_TEXT,
    file = "04_populations/png/population_marker_heatmap.png",
    controls = list(
      list(key = "args.scale_by", label = "Colour scale", type = "select",
           choices = c("Per marker (z-score)" = "marker", "Measured intensity" = "none")),
      list(key = "args.min_cells", label = "Fewest cells per sample", type = "number", min = 1, max = 1000)),
    make = function(v, s) {
      p <- panel_lines(s, "mfi")
      raw <- identical(s$args.scale_by, "none")
      c(p$code, fcall_assign("intensity", "fig_population_marker_heatmap", fig_args(p$var, OUTFILE,
          scale_by = opt(s, "args.scale_by"), min_cells = opt(s, "args.min_cells", int))),
        heat_code(v, "intensity", "population", "marker", "value",
          paste0("scale_fill_gradient2(low = fcs_colors()$heatmap_low, mid = fcs_colors()$heatmap_mid,\n",
                 "                       high = fcs_colors()$heatmap_high",
                 if (raw) ",\n                       midpoint = median(intensity$value))" else ")"),
          "Marker intensity per population", if (raw) "median\nintensity" else "z-score\n(within marker)",
          q_str("Median of the sample medians. Samples that passed QC.")))
    }),
  marker_grid = list(
    fun = "fig_marker_grid", label = "Marker intensity on the UMAP", section = "marker",
    needs = "cells", returns = "plot", multi = TRUE, text = TXT_MAP,
    file = "06_embedding/png/umap_markers.png", controls = list(C_MARK, C_NCOL),
    make = function(v, s) fcall_assign(v, "fig_marker_grid", fig_args("cells", lit(as.character(s$args.markers)), OUTFILE,
      ncol = opt(s, "args.ncol", int)))),
  marker_umaps_by_group = list(
    fun = "fig_marker_umaps_by_group", label = "One marker on the UMAP, per group", section = "marker",
    needs = "cells", returns = "files", multi = FALSE, text = TXT_MAP, controls = list(
      list(key = "args.marker", label = "Marker", type = "select", from = "markers"), C_GCOL),
    make = function(v, s) {
      m <- q_name(s$args.marker)
      c(sprintf("limits <- quantile(cells$%s, c(0.01, 0.99), na.rm = TRUE)", m),
        assign_to(v, paste(c(sprintf("ggplot(cells, aes(umap_1, umap_2, colour = %s))", m),
          "geom_point(size = 0.25, alpha = 0.6, stroke = 0)",
          sprintf("facet_wrap(vars(%s))", q_name(s$args.group_col)),
          "scale_colour_viridis_c(option = fcs_colors()$intensity_viridis,\n                         limits = as.numeric(limits), oob = scales::squish)",
          fcall("labs", list(x = "\"UMAP 1\"", y = "\"UMAP 2\"", title = q_str(paste(s$args.marker, "by", s$args.group_col)),
                             subtitle = "\"One colour scale for all groups\"")),
          "coord_equal()", "theme_cyto()"), collapse = " +\n  ")))
    }),
  multigraph_overlay = list(
    fun = "fig_multigraph_overlay", label = "Marker distributions per population and group", section = "marker",
    needs = "cells", returns = "list", multi = FALSE, text = DEFAULT_TEXT,
    file = "06_embedding/png/umap_multigraph_overlay.png",
    controls = list(C_MARK, C_GCOL, list(key = "args.part", label = "Part", type = "select",
      choices = c("Distributions" = "peaks", "UMAP" = "umap"))),
    make = function(v, s) c(
      fcall_assign("overlay", "fig_multigraph_overlay", fig_args("cells", OUTFILE,
        markers = lit(as.character(s$args.markers)), group_col = opt(s, "args.group_col"), reference = opt(s, "args.reference"))),
      sprintf("%s <- overlay$%s", v, s$args.part %||% "peaks"))),

  frequency_uncertainty = list(
    fun = "fig_frequency_uncertainty", label = "Uncertainty of each frequency", section = "gate",
    needs = "freq", returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "02_gating/png/frequency_uncertainty.png", controls = list(),
    make = function(v, s) fcall_assign(v, "fig_frequency_uncertainty", fig_args("freq", OUTFILE, group_of = "group"))),
  gating_qc = list(
    fun = "fig_gating_qc", label = "Cuts on the density of each marker", section = "gate",
    needs = "session", returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "02_gating/png/gating_qc.png", dpi = 200,
    controls = list(list(key = "args.samples", label = "Samples", type = "multi", from = "samples")),
    make = function(v, s) c(
      sprintf("shown <- %s", if (length(s$args.samples)) lit(as.character(s$args.samples)) else "names(session$populations)"),
      "cuts <- lapply(shown, function(id) {",
      "  gated <- session$populations[[id]]",
      "  list(sample_id = id, thresholds = gated$details,",
      "       marker_densities = as.list(as.data.frame(gated$tmat, check.names = FALSE)))",
      "})",
      fcall_assign(v, "fig_gating_qc", fig_args("cuts", OUTFILE, per_sample = "FALSE")))),
  threshold_drift = list(
    fun = "fig_threshold_drift", label = "Cuts compared between samples", section = "gate",
    needs = "thresholds", returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "02_gating/png/threshold_drift.png", controls = list(C_REF),
    make = function(v, s) { p <- panel_lines(s, "thresholds")
      c(p$code, fcall_assign(v, "fig_threshold_drift", fig_args(p$var, OUTFILE, group_of = "group",
        reference = opt(s, "args.reference")))) }),
  uncertainty_budget = list(
    fun = "fig_uncertainty_budget", label = "Which cut adds the most uncertainty", section = "gate",
    needs = "budget", returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "02_gating/png/uncertainty_budget.png", controls = list(),
    make = function(v, s) fcall_assign(v, "fig_uncertainty_budget", fig_args("budget", OUTFILE))),
  detection_limits = list(
    fun = "fig_detection_limits", label = "Limits of detection", section = "gate",
    needs = "freq", returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "02_gating/png/detection_limits.png", controls = list(),
    make = function(v, s) fcall_assign(v, "fig_detection_limits", fig_args("freq", OUTFILE))),
  acquisition_qc = list(
    fun = "fig_acquisition_qc", label = "Signal over acquisition time", section = "gate",
    needs = c("bins", "acq"), returns = "plot", multi = FALSE, text = DEFAULT_TEXT,
    file = "01_input/png/acquisition_qc.png", controls = list(),
    make = function(v, s) fcall_assign(v, "fig_acquisition_qc", fig_args("bins", OUTFILE, summary = "acq"))),
  recon_diagnostics = list(
    fun = "fig_recon_diagnostics", label = "Scatter and CD45 gates per sample (slow)", section = "gate",
    needs = "session", returns = "plot", multi = TRUE, text = TXT_MAP,
    file = "02_gating/png/recon_diagnostics.png",
    controls = list(list(key = "args.samples", label = "Samples", type = "multi", from = "samples")),
    make = function(v, s) fcall_assign(v, "fig_recon_diagnostics", fig_args(
      if (length(s$args.samples)) sprintf("session$recon[%s]", lit(as.character(s$args.samples))) else "session$recon", OUTFILE))),

  umap_overview = list(
    fun = "fig_umap_overview", label = "UMAP by population, sample and group", section = "umap",
    needs = "cells", returns = "plot", multi = TRUE, text = TXT_MAP,
    file = "06_embedding/png/umap_overview.png", controls = list(),
    make = function(v, s) fcall_assign(v, "fig_umap_overview", fig_args("cells", OUTFILE,
      feature_cols = lit(as.character(s$args.markers))))),
  umap_overview_by_group = list(
    fun = "fig_umap_overview_by_group", label = "UMAP side by side per group", section = "umap",
    needs = "cells", returns = "plot", multi = TRUE, text = TXT_MAP,
    file = "06_embedding/png/umap_overview_by_group.png", controls = list(C_GCOL),
    make = function(v, s) fcall_assign(v, "fig_umap_overview_by_group", fig_args("cells", OUTFILE,
      group_col = opt(s, "args.group_col"), feature_cols = lit(as.character(s$args.markers))))),
  density_by_sample = list(
    fun = "fig_density_by_sample", label = "Cell density on the UMAP", section = "umap",
    needs = "cells", returns = "plot", multi = FALSE, text = TXT_MAP,
    file = "06_embedding/png/umap_density.png", controls = list(
      list(key = "args.facet_by", label = "One plot per", type = "select", from = "cell_columns")),
    make = function(v, s) fcall_assign(v, "fig_density_by_sample", fig_args("cells", OUTFILE, facet_by = opt(s, "args.facet_by")))),
  batch_diagnostic = list(
    fun = "fig_batch_diagnostic", label = "Mixing of visits or batches", section = "umap",
    needs = "cells", returns = "plot", multi = TRUE, text = TXT_MAP, requires = "visit",
    file = "03_qc/png/batch_diagnostic.png", controls = list(),
    make = function(v, s) c("with_visit <- transform(cells, visit = visit[sample_id])",
      "mixing <- batch_mixing_report(with_visit, \"visit\")",
      fcall_assign(v, "fig_batch_diagnostic", fig_args("with_visit", "mixing", OUTFILE, batch_col = "\"visit\"")))),

  clinical_correlogram = list(fun = "fig_clinical_correlogram", returns = "plot", why = "clinical values"),
  clinical_detail = list(fun = "fig_clinical_detail", returns = "plot", why = "clinical values"),
  clinical_forest = list(fun = "fig_clinical_forest", returns = "plot", why = "clinical values"),
  clinical_heatmap = list(fun = "fig_clinical_heatmap", returns = "plot", why = "clinical values"),
  clinical_landscape = list(fun = "fig_clinical_landscape", returns = "plot", why = "clinical values"),
  clinical_trajectory = list(fun = "fig_clinical_trajectory", returns = "plot", why = "clinical values"),
  absolute_counts_qc = list(fun = "fig_absolute_counts_qc", returns = "plot", why = "a table of cell counts"),
  gate_strategy = list(fun = "fig_gate_strategy", returns = "plot", why = "single-cell values that a run does not save"),
  unmixing_qc = list(fun = "fig_unmixing_qc", returns = "plot", why = "single-cell values that a run does not save"),
  unmixing_sample = list(fun = "fig_unmixing_sample", returns = "plot", why = "single-cell values that a run does not save"),
  unsupervised_clusters = list(fun = "fig_unsupervised_clusters", returns = "plot", why = "a clustering run")
)

gen_plot <- function(id, s) {
  e <- CATALOG[[s$plot]]
  v <- var_name(id)
  c(e$make(v, s), gen_style(v, s, e$multi, e$text), v)
}
