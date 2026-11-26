set.seed(20261122)
expected_replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
output <- list()
for (config in list(list(scenario = "Sparse", index = 3), list(scenario = "Offset", index = 4))) {
  path <- paste0("reliability-oriented-design/output/timebudget_", tolower(config$scenario), "_true_",
                 config$index, "_t13000.csv")
  x <- read.csv(path)
  stopifnot(nrow(x) == 2 * expected_replicates,
            all(table(x$policy) == expected_replicates),
            all(x$total_time <= 13000), all(is.finite(x$bma_error)))
  reliability <- x[x$policy == "Reliability", ]
  entropy <- x[x$policy == "Entropy", ]
  reliability <- reliability[order(reliability$replicate), ]
  entropy <- entropy[order(entropy$replicate), ]
  indices <- matrix(sample.int(expected_replicates, expected_replicates * 5000,
                               replace = TRUE), nrow = expected_replicates)
  ratios <- sqrt(colMeans(matrix(reliability$bma_error[indices]^2,
                                 nrow = expected_replicates)) /
                   colMeans(matrix(entropy$bma_error[indices]^2,
                                   nrow = expected_replicates)))
  reductions <- 100 * (1 - ratios)
  output[[length(output) + 1]] <- data.frame(scenario = config$scenario,
    true_model = reliability$true_model[1], time_budget = 13000,
    replicates = expected_replicates,
    reliability_rmse = sqrt(mean(reliability$bma_error^2)),
    entropy_rmse = sqrt(mean(entropy$bma_error^2)),
    rmse_reduction = 100 * (1 - sqrt(mean(reliability$bma_error^2) /
                                      mean(entropy$bma_error^2))),
    lower = quantile(reductions, 0.025), upper = quantile(reductions, 0.975),
    reliability_time = mean(reliability$total_time), entropy_time = mean(entropy$total_time),
    reliability_batches = mean(reliability$batches), entropy_batches = mean(entropy$batches),
    reliability_failures = mean(reliability$failures), entropy_failures = mean(entropy$failures))
}
output <- do.call(rbind, output)
write.csv(output, "reliability-oriented-design/output/time_budget_summary.csv", row.names = FALSE)
print(output, row.names = FALSE)
