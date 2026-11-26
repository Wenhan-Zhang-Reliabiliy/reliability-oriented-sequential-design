source("reliability-oriented-design/R/model_discrimination.R")
set.seed(20261122)
scenarios <- c("Baseline", "Sparse", "Offset")
policies <- c("Entropy", "Cyclic", "Static", "Reliability")
files <- unlist(lapply(scenarios, function(scenario) {
  paste0("reliability-oriented-design/output/confirmatory_", tolower(scenario), "_true_", 1:4, ".csv")
}))
results <- do.call(rbind, lapply(files, read.csv))
results$true_h <- NA_real_
for (scenario in scenarios) {
  alpha <- if (scenario == "Sparse") log(1800) else log(1200)
  for (index in 1:4) {
    theta <- prior_for_spec(model_specs[index, ], alpha = alpha)$mean
    rows <- results$scenario == scenario & results$true_index == index
    results$true_h[rows] <- target_cloglog(theta, model_specs$family[index],
      model_specs$relation[index], -1.5, 1000)
  }
}
results$natural_error <- exp(-exp(results$bma_error + results$true_h)) -
  exp(-exp(results$true_h))

cell_summary <- do.call(rbind, lapply(split(results,
  list(results$scenario, results$true_model, results$policy), drop = TRUE), function(x) {
  data.frame(scenario = x$scenario[1], true_model = x$true_model[1], policy = x$policy[1],
    replicates = nrow(x), natural_bias = mean(x$natural_error),
    natural_rmse = sqrt(mean(x$natural_error^2)),
    true_reliability = exp(-exp(x$true_h[1])),
    h_bias = mean(x$bma_error), h_estimate_sd = sd(x$bma_error),
    h_bias_mcse = sd(x$bma_error) / sqrt(nrow(x)))
}))
write.csv(cell_summary, "reliability-oriented-design/output/secondary_cell_summary.csv", row.names = FALSE)

bootstrap_indices <- function(n) matrix(sample.int(n, n * 5000, replace = TRUE), nrow = n)
ratio_interval <- function(numerator, denominator, indices) {
  ratios <- sqrt(colMeans(matrix(numerator[indices]^2, nrow = nrow(indices))) /
                   colMeans(matrix(denominator[indices]^2, nrow = nrow(indices))))
  reductions <- 100 * (1 - ratios)
  c(estimate = 100 * (1 - sqrt(mean(numerator^2) / mean(denominator^2))),
    lower = unname(quantile(reductions, 0.025)),
    upper = unname(quantile(reductions, 0.975)))
}
difference_interval <- function(proposed, comparator, indices) {
  differences <- colMeans(matrix(proposed[indices] - comparator[indices], nrow = nrow(indices)))
  c(estimate = mean(proposed) - mean(comparator),
    lower = unname(quantile(differences, 0.025)),
    upper = unname(quantile(differences, 0.975)))
}
output <- list()
for (scenario in scenarios) for (index in 1:4) {
  cell <- results[results$scenario == scenario & results$true_index == index, ]
  indices <- bootstrap_indices(1000)
  reliability <- cell[cell$policy == "Reliability", ]
  reliability <- reliability[order(reliability$replicate), ]
  for (baseline in c("Entropy", "Static", "Cyclic")) {
    comparator <- cell[cell$policy == baseline, ]
    comparator <- comparator[order(comparator$replicate), ]
    values <- ratio_interval(reliability$natural_error, comparator$natural_error, indices)
    output[[length(output) + 1]] <- data.frame(type = "Natural-scale policy",
      scenario = scenario, true_model = reliability$true_model[1], comparison = baseline,
      estimate = values[1], lower = values[2], upper = values[3])
  }
  entropy <- cell[cell$policy == "Entropy", ]
  entropy <- entropy[order(entropy$replicate), ]
  values <- difference_interval(reliability$within_variance, entropy$within_variance, indices)
  output[[length(output) + 1]] <- data.frame(type = "Within-variance difference",
    scenario = scenario, true_model = reliability$true_model[1], comparison = "Reliability - Entropy",
    estimate = values[1], lower = values[2], upper = values[3])
  values <- difference_interval(reliability$bma_error, entropy$bma_error, indices)
  output[[length(output) + 1]] <- data.frame(type = "Bias difference",
    scenario = scenario, true_model = reliability$true_model[1], comparison = "Reliability - Entropy",
    estimate = values[1], lower = values[2], upper = values[3])
  for (estimator in c("map_error", "oracle_error")) {
    values <- ratio_interval(reliability$bma_error, reliability[[estimator]], indices)
    output[[length(output) + 1]] <- data.frame(type = "Estimator",
      scenario = scenario, true_model = reliability$true_model[1],
      comparison = paste("BMA vs", sub("_error", "", estimator)),
      estimate = values[1], lower = values[2], upper = values[3])
  }
}
output <- do.call(rbind, output)
write.csv(output, "reliability-oriented-design/output/secondary_comparisons.csv", row.names = FALSE)
print(aggregate(natural_error ~ scenario + true_model + policy, results, function(x) {
  sqrt(mean(x^2))
}), row.names = FALSE)
