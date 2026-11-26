time_summary <- read.csv("reliability-oriented-design/output/time_budget_summary.csv")
lines <- c("\\begin{tabular}{llccc}", "\\toprule",
  "Scenario & Model & \\shortstack{Mean hours under\\\\the 18-batch cap (R/E)} & RMSE reduction & \\shortstack{Mean batches under\\\\13,000 h (R/E)} \\\\",
  "\\midrule")
for (i in seq_len(nrow(time_summary))) {
  x <- time_summary[i, ]
  sensitivity <- read.csv(paste0("reliability-oriented-design/output/sensitivity_", tolower(x$scenario),
    "_true_", ifelse(x$scenario == "Sparse", 3, 4), "_p800_j0p01.csv"))
  reliability <- sensitivity[sensitivity$policy == "Reliability", ]
  entropy <- sensitivity[sensitivity$policy == "Entropy", ]
  lines <- c(lines, sprintf("%s & %s & %.0f/%.0f & %.1f\\%% [%.1f, %.1f] & %.1f/%.1f \\\\",
    x$scenario, x$true_model, mean(reliability$total_time), mean(entropy$total_time),
    x$rmse_reduction, x$lower, x$upper, x$reliability_batches, x$entropy_batches))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/time_budget_table.tex")

sensitivity <- read.csv("reliability-oriented-design/output/sensitivity_summary.csv")
lines <- c("\\begin{tabular}{llrrcc}", "\\toprule",
  "Scenario & Model & Particles & Jitter & RMSE reduction & Resamples, R/E \\\\",
  "\\midrule")
for (scenario in c("Sparse", "Offset")) for (particles in c(800, 3200)) {
  for (jitter in c(0.01, 0)) {
    x <- sensitivity[sensitivity$scenario == scenario &
      sensitivity$particles == particles & sensitivity$jitter == jitter, ]
    lines <- c(lines, sprintf("%s & %s & %d & %.2f & %.1f\\%% [%.1f, %.1f] & %.1f/%.1f \\\\",
      scenario, x$true_model, particles, jitter, x$rmse_reduction, x$lower, x$upper,
      x$reliability_resamples, x$entropy_resamples))
  }
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/particle_sensitivity_table.tex")
