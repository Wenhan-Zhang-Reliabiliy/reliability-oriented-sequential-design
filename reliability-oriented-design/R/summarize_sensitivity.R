set.seed(20261122)
configs <- expand.grid(scenario = c("Sparse", "Offset"), particles = c(800, 3200),
                       jitter = c(0.01, 0), stringsAsFactors = FALSE)
configs$true_index <- ifelse(configs$scenario == "Sparse", 3, 4)
expected_replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
output <- list()
for (i in seq_len(nrow(configs))) {
  config <- configs[i, ]
  jitter_tag <- gsub(".", "p", as.character(config$jitter), fixed = TRUE)
  path <- paste0("reliability-oriented-design/output/sensitivity_", tolower(config$scenario), "_true_",
    config$true_index, "_p", config$particles, "_j", jitter_tag, ".csv")
  x <- read.csv(path)
  stopifnot(nrow(x) == 2 * expected_replicates,
            all(table(x$policy) == expected_replicates), all(is.finite(x$bma_error)))
  reliability <- x[x$policy == "Reliability", ]
  entropy <- x[x$policy == "Entropy", ]
  reliability <- reliability[order(reliability$replicate), ]
  entropy <- entropy[order(entropy$replicate), ]
  stopifnot(identical(reliability$replicate, entropy$replicate))
  indices <- matrix(sample.int(expected_replicates, expected_replicates * 5000,
                               replace = TRUE), nrow = expected_replicates)
  ratios <- sqrt(colMeans(matrix(reliability$bma_error[indices]^2,
                                 nrow = expected_replicates)) /
                   colMeans(matrix(entropy$bma_error[indices]^2,
                                   nrow = expected_replicates)))
  reductions <- 100 * (1 - ratios)
  output[[i]] <- data.frame(scenario = config$scenario,
    true_model = reliability$true_model[1], particles = config$particles,
    jitter = config$jitter, replicates = expected_replicates,
    reliability_rmse = sqrt(mean(reliability$bma_error^2)),
    entropy_rmse = sqrt(mean(entropy$bma_error^2)),
    rmse_reduction = 100 * (1 - sqrt(mean(reliability$bma_error^2) /
                                      mean(entropy$bma_error^2))),
    lower = quantile(reductions, 0.025), upper = quantile(reductions, 0.975),
    reliability_time = mean(reliability$total_time), entropy_time = mean(entropy$total_time),
    reliability_resamples = mean(reliability$resample_count),
    entropy_resamples = mean(entropy$resample_count),
    min_pre_ess = min(x$min_pre_ess, na.rm = TRUE),
    reliability_seconds = mean(reliability$elapsed), entropy_seconds = mean(entropy$elapsed))
}
output <- do.call(rbind, output)
write.csv(output, "reliability-oriented-design/output/sensitivity_summary.csv", row.names = FALSE)
print(output, row.names = FALSE)
