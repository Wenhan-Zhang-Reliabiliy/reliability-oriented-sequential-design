comparisons <- read.csv("reliability-oriented-design/output/static_reliability_comparisons.csv")
scenarios <- c("Baseline", "Sparse", "Offset")
models <- c("W-L", "W-Q", "LN-L", "LN-Q")
lines <- c("\\begin{tabular}{llrrcc}", "\\toprule",
  "Scenario & Model & Online RMSE & Static RMSE & $h$ reduction & Natural-scale reduction \\\\",
  "\\midrule")
for (scenario in scenarios) for (model in models) {
  x <- comparisons[comparisons$scenario == scenario & comparisons$true_model == model, ]
  h <- x[x$scale == "h", ]
  natural <- x[x$scale == "natural", ]
  lines <- c(lines, sprintf("%s & %s & %.3f & %.3f & %.1f\\%% [%.1f, %.1f] & %.1f\\%% [%.1f, %.1f] \\\\",
    scenario, model, h$reliability_rmse, h$static_rmse, h$reduction, h$lower, h$upper,
    natural$reduction, natural$lower, natural$upper))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/static_reliability_table.tex")

monotone <- read.csv("reliability-oriented-design/output/monotone_summary.csv")
policy_order <- c("Entropy", "Cyclic", "Static", "Static-Reliability", "Reliability")
monotone <- monotone[match(policy_order, monotone$policy), ]
lines <- c("\\begin{tabular}{lrrrr}", "\\toprule",
  "Policy & Correct-model rate & RMSE of $h$ & Natural-scale RMSE & Oracle RMSE \\\\",
  "\\midrule")
for (i in seq_len(nrow(monotone))) {
  lines <- c(lines, sprintf("%s & %.3f & %.3f & %.4f & %.3f \\\\",
    monotone$policy[i], monotone$correct_rate[i], monotone$h_rmse[i],
    monotone$natural_rmse[i], monotone$oracle_rmse[i]))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/monotone_table.tex")
