# The statistics questions: what is asked, which test answers it and why, and the
# code for it. Every group test gets one value per donor.

QUESTIONS <- list(
  abundance = list(
    label = "Do groups differ in population frequency?", needs = "freq", design = "groups",
    test = "Wilcoxon rank-sum test (exact), one value per donor",
    why = paste("It compares two sets of donors without assuming a normal distribution, which cannot",
                "be checked with few donors. Samples of the same donor are first reduced to their median,",
                "because they are not independent.")),
  logratio = list(
    label = "Does the difference hold on log-ratios?", needs = "freq", design = "groups",
    test = "Wilcoxon rank-sum test on centred log-ratios, one value per donor",
    why = paste("Percentages add up to 100, so one population can fall only because another rises.",
                "Log-ratios remove this. A difference that is found both ways does not come from the",
                "percentages alone.")),
  paired = list(
    label = "Do paired samples change?", needs = "freq", design = "visits",
    test = "Wilcoxon signed-rank test (exact), pairs of the same donor",
    why = paste("Each donor is compared with itself, so differences between donors do not hide the change.",
                "Only donors with both visits are used.")),
  marker = list(
    label = "Does marker expression differ within a population?", needs = c("mfi", "session"), design = "groups",
    test = "Wilcoxon rank-sum test (exact) per population and marker, one value per donor",
    why = paste("The unit is the donor, not the cell. Markers that define a population are left out, since",
                "their value is fixed by the gate.")),
  mixed = list(
    label = "Do frequencies change over repeated visits?", needs = "freq", design = "visits",
    test = "Mixed model of cell counts with a donor effect",
    why = paste("Donors with a missing visit still count, and the model uses the number of cells behind",
                "each percentage. It assumes more than the paired test does."))
)

CORRECTION <- "Benjamini-Hochberg, over all tests in this table"

gen_stats <- function(id, s) {
  v <- var_name(id); d <- var_name(id, "d"); t <- var_name(id, "tests")
  ref <- opt(s, "args.reference")
  keep <- if (length(s$args.populations)) sprintf("%s <- %s[%s$population %%in%% %s, ]", d, d, d,
                                                 lit(as.character(s$args.populations)))
  donors <- function(d, table, ...) sub("group_of_donor", var_name(id, "groups"), donor_lines(d, table, ...), fixed = TRUE)
  grp <- var_name(id, "groups")
  value <- "pct_of_cd45_pos"; ylab <- "% of CD45+"; facet <- "population"
  body <- switch(s$question,
    abundance = c(donors(d, "freq", value), keep,
      "# donors per group", sprintf("table(%s)", grp),
      fcall_assign(t, "stats_group_comparison", list(d, grp, reference = ref, value_col = q_str(value)))),
    logratio = {
      ylab <- "centred log-ratio"
      raw <- var_name(id, "raw")
      out <- c("# log-ratios of the percentages of each sample",
        sprintf("%s <- clr_frequencies(subset(freq, qc_status == \"pass\" & !is_control))", raw),
        donors(d, raw, c(value, "clr")), "# donors per group", sprintf("table(%s)", grp),
        fcall_assign(paste0(t, "_percent"), "stats_group_comparison", list(d, grp, reference = ref, value_col = q_str(value))),
        fcall_assign(t, "stats_group_comparison", list(d, grp, reference = ref, value_col = "\"clr\"")),
        "# does the result agree with the test on percentages?",
        sprintf("compositional_concordance(%s_percent, %s)", t, t))
      value <- "clr"; out
    },
    marker = {
      value <- s$args.measure %||% "median_asinh"
      ylab <- if (value == "pct_positive") "% positive" else "median intensity (transformed)"
      facet <- "population + marker"
      c(donors(d, "mfi", c("median_asinh", "pct_positive", "n_cells"), c("population", "marker"), 20), keep,
        sprintf("%s <- subset(%s, !mapply(function(p, m) m %%in%% names(session$spec[[p]]), population, marker))", d, d),
        "# donors per group", sprintf("table(%s)", grp),
        fcall_assign(t, "stats_marker_state", list(d, grp, reference = ref, measures = q_str(value))))
    },
    paired = c(
      sprintf("%s <- subset(freq, qc_status == \"pass\" & !is_control)", d), keep,
      sprintf("%s$donor <- donor[%s$sample_id]", d, d), sprintf("%s$visit <- visit[%s$sample_id]", d, d),
      if (length(s$args.visits)) sprintf("%s <- subset(%s, visit %%in%% %s)", d, d, lit(as.character(s$args.visits))),
      "# donors per visit", sprintf("tapply(%s$donor, %s$visit, function(i) length(unique(i)))", d, d),
      fcall_assign(t, "stats_paired_comparison", list(d, "donor", "visit", reference = ref, value_col = q_str(value)))),
    mixed = c(
      sprintf("%s <- subset(freq, qc_status == \"pass\" & !is_control)", d), keep,
      sprintf("%s$donor <- donor[%s$sample_id]", d, d), sprintf("%s$visit <- visit[%s$sample_id]", d, d),
      "# donors per visit", sprintf("tapply(%s$donor, %s$visit, function(i) length(unique(i)))", d, d),
      fcall_assign(t, "stats_mixed_abundance", list(d, "donor", "visit", reference_time = ref, seed = "1"))))
  timed <- s$question %in% c("paired", "mixed")
  min_n <- if (timed) "3 donors with both visits" else "3 donors in each of two groups"
  key <- if (s$question == "marker") "c(\"population\", \"marker\")" else "\"population\""
  show <- c(sprintf("if (is.null(%s)) message(%s) else", t, q_str(paste0("No test: it needs at least ", min_n, "."))),
            sprintf("  %s", t))
  note <- sprintf("if (is.null(%s)) %s else\n    %s", t, q_str(paste0("Not tested: fewer than ", min_n)),
                  q_str(paste0(QUESTIONS[[s$question]]$test, ". p adjusted (BH) over all tests")))
  lab_p <- if (s$question == "mixed") NULL else c(
    sprintf("if (!is.null(%s))", t),
    sprintf("  %s <- %s + geom_text(data = %s, aes(x = %s, y = Inf,\n    label = sprintf(\"p = %%.2g\\nadj. %%.2g\", p_value, p_adj_BH)),\n    vjust = 1.2, size = 2.6, inherit.aes = FALSE)", v, v, t,
            if (timed) "comparison_condition" else "comparison_group"))
  x <- if (timed) "visit" else "group"
  g <- c(sprintf("ggplot(%s, aes(%s, %s))", d, x, q_name(value)),
    if (timed) c("geom_line(aes(group = donor), colour = \"grey65\", linewidth = 0.4)", "geom_point(aes(colour = donor), size = 1.5)")
    else c("geom_boxplot(outlier.shape = NA, width = 0.55, linewidth = 0.35)",
           sprintf("geom_point(aes(colour = %s), size = 1.6,\n             position = position_jitter(width = 0.12, height = 0, seed = 1))", x)),
    if (length(s$colours)) fcall("scale_colour_manual", list(values = lit(unlist(s$colours)))),
    sprintf("facet_wrap(~ %s, scales = \"free_y\")", facet),
    "scale_y_continuous(expand = expansion(mult = c(0.05, 0.3)))",
    fcall("labs", list(x = "NULL", y = q_str(ylab), title = q_str(QUESTIONS[[s$question]]$label), subtitle = note)),
    "theme_cyto()", "theme(axis.text.x = element_text(angle = 30, hjust = 1))")
  c(body, show, "", assign_to(v, paste(g, collapse = " +\n  ")), lab_p, gen_style(v, s), v)
}
