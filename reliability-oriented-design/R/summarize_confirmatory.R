set.seed(20261121)
scenario_levels <- strsplit(Sys.getenv("PAPER2_SCENARIOS", "Baseline,Sparse,Offset"),
                            ",", fixed = TRUE)[[1]]
expected_replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
output_tag <- Sys.getenv("PAPER2_OUTPUT_TAG", "")
policies <- c("Entropy", "Cyclic", "Static", "Reliability")
files <- unlist(lapply(scenario_levels, function(scenario) {
  paste0("reliability-oriented-design/output/confirmatory_", tolower(scenario), "_true_", 1:4, ".csv")
}))
stopifnot(all(file.exists(files)))
results <- do.call(rbind, lapply(files, read.csv))
stopifnot(nrow(results) == length(files) * expected_replicates * length(policies),
          all(table(results$scenario, results$true_model, results$policy) == expected_replicates),
          all(is.finite(results$bma_error)), all(is.finite(results$oracle_error)),
          all(results$total_variance >= 0),
          max(abs(results$within_variance + results$between_variance -
                    results$total_variance)) < 1e-8)

cell_summary <- do.call(rbind, lapply(split(results,
  list(results$scenario, results$true_model, results$policy), drop = TRUE), function(x) {
  data.frame(scenario = x$scenario[1], true_model = x$true_model[1], policy = x$policy[1],
    replicates = nrow(x), correct_rate = mean(x$correct),
    mean_true_probability = mean(x$true_probability),
    bma_bias = mean(x$bma_error), bma_rmse = sqrt(mean(x$bma_error^2)),
    map_rmse = sqrt(mean(x$map_error^2)),
    misspecified_rmse = sqrt(mean(x$misspecified_error^2)),
    oracle_rmse = sqrt(mean(x$oracle_error^2)),
    mean_within_variance = mean(x$within_variance),
    mean_between_variance = mean(x$between_variance),
    mean_between_fraction = mean(x$between_fraction),
    mean_seconds = mean(x$elapsed), minimum_ess = min(x$min_ess))
}))
write.csv(cell_summary, paste0("reliability-oriented-design/output/confirmatory_cell_summary", output_tag, ".csv"),
          row.names = FALSE)

comparisons <- list()
for (scenario in scenario_levels) {
  for (true_index in 1:4) {
    for (baseline in c("Entropy", "Static", "Cyclic")) {
      proposed <- results[results$scenario == scenario & results$true_index == true_index &
                            results$policy == "Reliability", ]
      comparator <- results[results$scenario == scenario & results$true_index == true_index &
                              results$policy == baseline, ]
      proposed <- proposed[order(proposed$replicate), ]
      comparator <- comparator[order(comparator$replicate), ]
      stopifnot(identical(proposed$replicate, comparator$replicate))
      indices <- matrix(sample.int(expected_replicates, expected_replicates * 5000,
                                   replace = TRUE), nrow = expected_replicates)
      ratios <- sqrt(colMeans(matrix(proposed$bma_error[indices]^2,
                                     nrow = expected_replicates)) /
                       colMeans(matrix(comparator$bma_error[indices]^2,
                                       nrow = expected_replicates)))
      reductions <- 100 * (1 - ratios)
      correct_differences <- colMeans(matrix(proposed$correct[indices] -
                                               comparator$correct[indices],
                                             nrow = expected_replicates))
      comparisons[[length(comparisons) + 1]] <- data.frame(
        scenario = scenario, true_model = proposed$true_model[1], policy = "Reliability",
        baseline = baseline, replicates = expected_replicates,
        reliability_rmse = sqrt(mean(proposed$bma_error^2)),
        baseline_rmse = sqrt(mean(comparator$bma_error^2)),
        rmse_reduction = 100 * (1 - sqrt(mean(proposed$bma_error^2) /
                                          mean(comparator$bma_error^2))),
        rmse_lower = quantile(reductions, 0.025),
        rmse_upper = quantile(reductions, 0.975),
        correct_difference = mean(proposed$correct) - mean(comparator$correct),
        correct_lower = quantile(correct_differences, 0.025),
        correct_upper = quantile(correct_differences, 0.975))
    }
  }
}
comparisons <- do.call(rbind, comparisons)
write.csv(comparisons, paste0("reliability-oriented-design/output/confirmatory_comparisons", output_tag, ".csv"),
          row.names = FALSE)
print(cell_summary, row.names = FALSE)
