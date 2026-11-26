x <- read.csv("reliability-oriented-design/output/offline_posterior_validation_summary.csv")
convergence <- read.csv("reliability-oriented-design/output/quadrature_convergence_summary.csv")
high_order <- read.csv("reliability-oriented-design/output/quadrature_high_order_summary.csv")
x <- x[match(c("Baseline", "Sparse", "Offset"), x$scenario), ]
convergence <- convergence[match(x$scenario, convergence$scenario), ]
high_order <- high_order[match(x$scenario, high_order$scenario), ]
stopifnot(identical(x$scenario, convergence$scenario), identical(x$scenario, high_order$scenario),
          all(x$adaptive_decisions == 12))
lines <- c("\\begin{tabular}{llrrrrrr}", "\\toprule",
  "Scenario & Model & \\shortstack{Max. $|\\Delta\\pi_m|$\\\\800 vs 12} & \\shortstack{Median $|\\Delta\\bar h|$\\\\800 vs 12} & \\shortstack{Particle agreement\\\\800/3200} & \\shortstack{Median utility gap\\\\800/3200} & \\shortstack{Agreement\\\\12/14} & \\shortstack{Agreement\\\\12/18} \\\\",
  "\\midrule")
for (i in seq_len(nrow(x))) {
  lines <- c(lines, sprintf("%s & %s & %.3f & %.3f & %d/12, %d/12 & %.1f\\%%/%.1f\\%% & %d/12 & %d/12 \\\\",
    x$scenario[i], x$true_model[i], x$max_probability_error[i], x$median_absolute_h_error[i],
    x$agreement_800_count[i], x$agreement_3200_count[i],
    100 * x$median_relative_regret[i], 100 * x$median_relative_regret_3200[i],
    round(12 * convergence$design_agreement_12_14[i]),
    round(12 * high_order$design_agreement_12_18[i])))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/offline_validation_table.tex")
