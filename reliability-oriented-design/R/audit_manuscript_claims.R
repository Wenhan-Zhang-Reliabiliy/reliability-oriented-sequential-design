comparisons <- read.csv("reliability-oriented-design/output/confirmatory_comparisons.csv")
summary <- read.csv("reliability-oriented-design/output/confirmatory_cell_summary.csv")
case <- read.csv("reliability-oriented-design/output/voltage_case_trajectory.csv")
stopifnot(nrow(comparisons) == 36)
entropy <- comparisons[comparisons$baseline == "Entropy", ]
static <- comparisons[comparisons$baseline == "Static", ]
cyclic <- comparisons[comparisons$baseline == "Cyclic", ]
stopifnot(identical(round(range(entropy$rmse_reduction), 1), c(-1.7, 41.3)),
          identical(round(range(static$rmse_reduction), 1), c(0.3, 39.3)),
          identical(round(range(cyclic$rmse_reduction), 1), c(11.7, 39.0)),
          sum(entropy$rmse_lower > 0) == 11,
          sum(static$rmse_lower > 0) == 11,
          sum(cyclic$rmse_lower > 0) == 12,
          sum(entropy$correct_difference < 0) == 8)
lnq_entropy <- entropy[entropy$true_model == "LN-Q", ]
lnq_entropy <- lnq_entropy[match(c("Baseline", "Sparse", "Offset"), lnq_entropy$scenario), ]
stopifnot(identical(round(lnq_entropy$rmse_reduction, 1), c(31.4, 41.3, 34.9)))
reliability <- summary[summary$policy == "Reliability", ]
entropy_summary <- summary[summary$policy == "Entropy", ]
keys <- c("scenario", "true_model")
entropy_summary <- entropy_summary[match(do.call(paste, reliability[keys]),
                                         do.call(paste, entropy_summary[keys])), ]
stopifnot(all(reliability$bma_rmse < reliability$map_rmse),
          all(reliability$oracle_rmse < reliability$bma_rmse),
          all(reliability$mean_within_variance < entropy_summary$mean_within_variance))
secondary <- read.csv("reliability-oriented-design/output/secondary_comparisons.csv")
natural <- secondary[secondary$type == "Natural-scale policy", ]
map <- secondary[secondary$type == "Estimator" & secondary$comparison == "BMA vs map", ]
oracle <- secondary[secondary$type == "Estimator" & secondary$comparison == "BMA vs oracle", ]
within <- secondary[secondary$type == "Within-variance difference", ]
stopifnot(nrow(natural) == 36,
          sum(natural$comparison == "Entropy" & natural$lower > 0) == 9,
          sum(natural$comparison == "Static" & natural$lower > 0) == 9,
          sum(natural$comparison == "Cyclic" & natural$lower > 0) == 12,
          nrow(map) == 12, all(map$lower > 0),
          nrow(oracle) == 12, all(oracle$upper < 0),
          nrow(within) == 12, all(within$upper < 0))
time_summary <- read.csv("reliability-oriented-design/output/time_budget_summary.csv")
stopifnot(all(time_summary$replicates == 1000),
          all(time_summary$reliability_time == 13000),
          all(time_summary$entropy_time == 13000),
          round(time_summary$rmse_reduction[time_summary$scenario == "Sparse"], 1) == -3.0,
          round(time_summary$lower[time_summary$scenario == "Sparse"], 1) == -7.9,
          round(time_summary$rmse_reduction[time_summary$scenario == "Offset"], 1) == 24.2,
          round(time_summary$lower[time_summary$scenario == "Offset"], 1) == 20.6)
particle_summary <- read.csv("reliability-oriented-design/output/sensitivity_summary.csv")
stopifnot(nrow(particle_summary) == 8, all(particle_summary$replicates == 1000),
          all(particle_summary$lower[particle_summary$scenario == "Offset"] > 0),
          all(particle_summary$lower[particle_summary$scenario == "Sparse"] < 0),
          all(particle_summary$upper[particle_summary$scenario == "Sparse"] > 0))
high_particles <- particle_summary[particle_summary$particles == 3200 &
                                     particle_summary$jitter == 0.01, ]
stopifnot(round(high_particles$rmse_reduction[high_particles$scenario == "Sparse"], 1) == 4.0,
          round(high_particles$rmse_reduction[high_particles$scenario == "Offset"], 1) == 35.9)
final_case <- case[case$observation == "Current-status", ]
final_case <- final_case[match(c("W-L", "W-Q", "LN-L", "LN-Q"), final_case$model), ]
stopifnot(identical(round(final_case$probability, 3), c(0.273, 0.273, 0.227, 0.227)),
          final_case$probability[1] == final_case$probability[2],
          final_case$probability[3] == final_case$probability[4],
          round(final_case$bma_estimate[1], 4) == -10.8778,
          round(final_case$transformed_reliability[1], 6) == 0.999981,
          round(final_case$bma_reliability[1], 4) == 0.7375,
          round(final_case$bma_reliability_median[1], 4) == 0.9836,
          round(final_case$total_variance[1], 3) == 1500.908,
          round(final_case$within_variance[1], 3) == 1428.602,
          round(final_case$between_variance[1], 3) == 72.306,
          round(100 * final_case$between_fraction[1], 2) == 4.82)
exact_case <- case[case$observation == "Exact times", ]
stopifnot(round(exact_case$bma_reliability[1], 4) == 0.7180,
          round(exact_case$bma_reliability_median[1], 4) == 0.9916,
          round(exact_case$total_variance[1], 3) == 1112.063)
sensitivity <- do.call(rbind, lapply(c("_seed1", "_seed2"), function(tag) {
  x <- read.csv(paste0("reliability-oriented-design/output/voltage_case_trajectory", tag, ".csv"))
  x[x$observation == "Current-status", ]
}))
stopifnot(identical(round(unique(sensitivity$bma_reliability), 4), c(0.7406, 0.7412)),
          identical(round(unique(sensitivity$bma_reliability_median), 4), c(0.9844, 0.9847)))
distribution <- read.csv("reliability-oriented-design/output/voltage_reliability_distribution.csv")
for (observation in c("Current-status", "Exact times")) {
  x <- distribution[distribution$observation == observation, ]
  stopifnot(nrow(x) == 1001, all(diff(x$cdf) >= -1e-12),
            all(x$cdf >= -1e-12), all(x$cdf <= 1 + 1e-12),
            abs(max(x$cdf) - 1) < 1e-12)
}
offline <- read.csv("reliability-oriented-design/output/offline_posterior_validation_summary.csv")
stopifnot(nrow(offline) == 3, all(is.finite(offline$max_probability_error)),
          round(offline$max_probability_error[offline$scenario == "Baseline"], 3) == 0.039,
          round(offline$max_probability_error[offline$scenario == "Sparse"], 3) == 0.030,
          round(offline$max_probability_error[offline$scenario == "Offset"], 3) == 0.045)
stopifnot(all(offline$adaptive_decisions == 12),
          offline$agreement_800_count[offline$scenario == "Baseline"] == 12,
          offline$agreement_800_count[offline$scenario == "Sparse"] == 12,
          offline$agreement_800_count[offline$scenario == "Offset"] == 11,
          all(offline$agreement_3200_count == 12),
          all(offline$median_relative_regret == 0),
          all(offline$median_relative_regret_3200 == 0))
convergence <- read.csv("reliability-oriented-design/output/quadrature_convergence_summary.csv")
high_order <- read.csv("reliability-oriented-design/output/quadrature_high_order_summary.csv")
stopifnot(all(convergence$design_agreement_12_14 == 1),
          all(high_order$design_agreement_12_18 == 1),
          round(convergence$median_utility_relative_difference[convergence$scenario == "Baseline"], 3) == 0.003,
          round(convergence$median_utility_relative_difference[convergence$scenario == "Sparse"], 3) == -0.001,
          round(convergence$median_utility_relative_difference[convergence$scenario == "Offset"], 3) == -0.009,
          round(high_order$median_utility_relative_difference[high_order$scenario == "Baseline"], 3) == 0.007,
          round(high_order$median_utility_relative_difference[high_order$scenario == "Sparse"], 3) == -0.001,
          round(high_order$median_utility_relative_difference[high_order$scenario == "Offset"], 3) == -0.003,
          max(convergence$max_fixed_design_utility_relative_difference) < 0.03,
          max(high_order$max_fixed_design_utility_relative_difference) < 0.03)
candidates <- read.csv("reliability-oriented-design/output/quadrature_candidate_diagnostics.csv")
stopifnot(nrow(candidates) == 648,
          max(abs(candidates$marginal_probability_sum - 1)) < 1e-8,
          max(candidates$max_conditional_probability_sum_error) < 1e-8,
          max(abs(candidates$mean_recovery_error)) < 1e-8,
          max(abs(candidates$utility - candidates$identity_utility)) < 1e-8,
          all(candidates$utility >= -1e-8),
          all(candidates$utility <= candidates$current_variance + 1e-8))
static_new <- read.csv("reliability-oriented-design/output/static_reliability_comparisons.csv")
stopifnot(nrow(static_new) == 24,
          identical(round(range(static_new$reduction[static_new$scale == "h"]), 1), c(-1.7, 3.2)),
          sum(static_new$lower[static_new$scale == "h"] > 0) == 1,
          sum(static_new$upper[static_new$scale == "h"] < 0) == 1,
          sum(static_new$lower[static_new$scale == "natural"] > 0) == 1,
          sum(static_new$upper[static_new$scale == "natural"] < 0) == 0)
monotone_new <- read.csv("reliability-oriented-design/output/monotone_comparisons.csv")
stopifnot(round(monotone_new$reduction[monotone_new$baseline == "Entropy" &
                                         monotone_new$scale == "h"], 1) == 37.2,
          round(monotone_new$reduction[monotone_new$baseline == "Entropy" &
                                         monotone_new$scale == "natural"], 1) == 28.0,
          round(monotone_new$reduction[monotone_new$baseline == "Static-Reliability" &
                                         monotone_new$scale == "h"], 1) == -2.0)
lines <- c("All audited manuscript claims agree with canonical outputs.",
  paste("Comparisons:", nrow(comparisons), "paired policy comparisons"),
  paste("Entropy reduction range:", paste(round(range(entropy$rmse_reduction), 3), collapse = " to ")),
  paste("Static reduction range:", paste(round(range(static$rmse_reduction), 3), collapse = " to ")),
  paste("Cyclic reduction range:", paste(round(range(cyclic$rmse_reduction), 3), collapse = " to ")),
  paste("Negative correct-model differences versus entropy:", sum(entropy$correct_difference < 0)),
  paste("LN-Q entropy reductions:", paste(round(lnq_entropy$rmse_reduction, 3), collapse = ", ")),
  paste("Voltage BMA reliability:", final_case$bma_reliability[1]),
  paste("Voltage between-model fraction:", final_case$between_fraction[1]))
writeLines(lines, "reliability-oriented-design/output/claim_audit.txt")
cat(paste(lines, collapse = "\n"), "\n")
