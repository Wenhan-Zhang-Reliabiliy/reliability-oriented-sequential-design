summary <- read.csv("reliability-oriented-design/output/confirmatory_cell_summary.csv")
comparisons <- read.csv("reliability-oriented-design/output/confirmatory_comparisons.csv")
scenarios <- c("Baseline", "Sparse", "Offset")
models <- c("W-L", "W-Q", "LN-L", "LN-Q")
policies <- c("Entropy", "Cyclic", "Static", "Reliability")

lines <- c("\\begin{tabular}{llrrrrrrrr}", "\\toprule",
  "& & \\multicolumn{4}{c}{Correct-model rate} & \\multicolumn{4}{c}{RMSE of $h$} \\\\",
  "\\cmidrule(lr){3-6} \\cmidrule(lr){7-10}",
  "Scenario & Model & Ent. & Cyc. & Sta. & Rel. & Ent. & Cyc. & Sta. & Rel. \\\\",
  "\\midrule")
for (scenario in scenarios) for (model in models) {
  x <- summary[summary$scenario == scenario & summary$true_model == model, ]
  x <- x[match(policies, x$policy), ]
  lines <- c(lines, sprintf("%s & %s & %.3f & %.3f & %.3f & %.3f & %.3f & %.3f & %.3f & %.3f \\\\",
    scenario, model, x$correct_rate[1], x$correct_rate[2], x$correct_rate[3], x$correct_rate[4],
    x$bma_rmse[1], x$bma_rmse[2], x$bma_rmse[3], x$bma_rmse[4]))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/confirmatory_policy_table.tex")

format_reduction <- function(x) {
  sprintf("%.1f\\%% [%.1f, %.1f]", x$rmse_reduction, x$rmse_lower, x$rmse_upper)
}
lines <- c("\\begin{tabular}{llccc}", "\\toprule",
  "Scenario & Model & vs Entropy & vs Static & vs Cyclic \\\\", "\\midrule")
for (scenario in scenarios) for (model in models) {
  x <- comparisons[comparisons$scenario == scenario & comparisons$true_model == model &
                     comparisons$policy == "Reliability", ]
  x <- x[match(c("Entropy", "Static", "Cyclic"), x$baseline), ]
  lines <- c(lines, paste(scenario, model, paste(vapply(seq_len(nrow(x)),
    function(i) format_reduction(x[i, ]), character(1)), collapse = " & "), sep = " & "))
  lines[length(lines)] <- paste0(lines[length(lines)], " \\\\")
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/confirmatory_comparison_table.tex")

lines <- c("\\begin{tabular}{llrrrrr}", "\\toprule",
  "Scenario & Model & BMA & MAP & Oracle & Within var. & Between var. \\\\", "\\midrule")
for (scenario in scenarios) for (model in models) {
  x <- summary[summary$scenario == scenario & summary$true_model == model &
                 summary$policy == "Reliability", ]
  lines <- c(lines, sprintf("%s & %s & %.3f & %.3f & %.3f & %.3f & %.3f \\\\",
    scenario, model, x$bma_rmse, x$map_rmse, x$oracle_rmse,
    x$mean_within_variance, x$mean_between_variance))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/confirmatory_inference_table.tex")

trajectory <- read.csv("reliability-oriented-design/output/voltage_case_trajectory.csv")
lines <- c("\\begin{tabular}{llrrr}", "\\toprule",
  "Observation & Model & Posterior probability & Mean of $h$ & Mean of $R$ \\\\",
  "\\midrule")
for (observation in c("Current-status", "Exact times")) {
  x <- trajectory[trajectory$observation == observation, ]
  x <- x[match(models, x$model), ]
  for (i in seq_len(nrow(x))) {
    lines <- c(lines, sprintf("%s & %s & %.3f & %.3f & %.4f \\\\", observation,
      x$model[i], x$probability[i], x$estimate[i], x$model_reliability[i]))
  }
  lines <- c(lines, sprintf("%s & BMA & -- & %.3f & %.4f \\\\", observation,
    x$bma_estimate[1], x$bma_reliability[1]), "\\midrule")
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/case_table.tex")

secondary <- read.csv("reliability-oriented-design/output/secondary_comparisons.csv")
secondary_summary <- read.csv("reliability-oriented-design/output/secondary_cell_summary.csv")
natural <- secondary[secondary$type == "Natural-scale policy" &
                       secondary$comparison == "Entropy", ]
lines <- c("\\begin{tabular}{llrrrc}", "\\toprule",
  "Scenario & Model & True $R$ & Entropy RMSE & Reliability RMSE & Reduction \\\\",
  "\\midrule")
for (scenario in scenarios) for (model in models) {
  x <- natural[natural$scenario == scenario & natural$true_model == model, ]
  entropy_row <- secondary_summary[secondary_summary$scenario == scenario &
    secondary_summary$true_model == model & secondary_summary$policy == "Entropy", ]
  reliability_row <- secondary_summary[secondary_summary$scenario == scenario &
    secondary_summary$true_model == model & secondary_summary$policy == "Reliability", ]
  lines <- c(lines, sprintf("%s & %s & %.4f & %.4f & %.4f & %.1f\\%% [%.1f, %.1f] \\\\",
    scenario, model, entropy_row$true_reliability, entropy_row$natural_rmse,
    reliability_row$natural_rmse, x$estimate, x$lower, x$upper))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "reliability-oriented-design/manuscript/natural_scale_table.tex")
