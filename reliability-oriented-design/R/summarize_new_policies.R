source("reliability-oriented-design/R/model_discrimination.R")
set.seed(20261123)
scenarios <- c("Baseline", "Sparse", "Offset")
policies <- c("Entropy", "Cyclic", "Static", "Reliability")
expected_replicates <- 1000

true_h_for <- function(scenario, index) {
  alpha <- if (scenario == "Sparse") log(1800) else log(1200)
  theta <- prior_for_spec(model_specs[index, ], alpha = alpha)$mean
  if (scenario == "Monotone" && model_specs$relation[index] == "Quadratic") {
    theta[length(theta) - 1] <- -0.25
  }
  target_cloglog(theta, model_specs$family[index], model_specs$relation[index], -1.5, 1000)
}
natural_errors <- function(x, scenario, index) {
  truth <- true_h_for(scenario, index)
  exp(-exp(x$bma_error + truth)) - exp(-exp(truth))
}
bootstrap_ratio <- function(proposed, comparator) {
  n <- length(proposed)
  indices <- matrix(sample.int(n, n * 5000, replace = TRUE), nrow = n)
  ratios <- sqrt(colMeans(matrix(proposed[indices]^2, nrow = n)) /
                   colMeans(matrix(comparator[indices]^2, nrow = n)))
  reductions <- 100 * (1 - ratios)
  c(reduction = 100 * (1 - sqrt(mean(proposed^2) / mean(comparator^2))),
    lower = unname(quantile(reductions, 0.025)),
    upper = unname(quantile(reductions, 0.975)))
}

static_summary <- list()
static_comparisons <- list()
for (scenario in scenarios) for (index in 1:4) {
  static <- read.csv(paste0("reliability-oriented-design/output/staticreliability_", tolower(scenario),
                            "_true_", index, ".csv"))
  main <- read.csv(paste0("reliability-oriented-design/output/confirmatory_", tolower(scenario),
                          "_true_", index, ".csv"))
  online <- main[main$policy == "Reliability", ]
  static <- static[order(static$replicate), ]
  online <- online[order(online$replicate), ]
  stopifnot(nrow(static) == expected_replicates, nrow(online) == expected_replicates,
            identical(static$replicate, online$replicate), all(is.finite(static$bma_error)))
  static$natural_error <- natural_errors(static, scenario, index)
  online$natural_error <- natural_errors(online, scenario, index)
  static_summary[[length(static_summary) + 1]] <- data.frame(scenario = scenario,
    true_model = static$true_model[1], policy = "Static-Reliability",
    replicates = nrow(static), correct_rate = mean(static$correct),
    h_bias = mean(static$bma_error), h_rmse = sqrt(mean(static$bma_error^2)),
    natural_rmse = sqrt(mean(static$natural_error^2)),
    oracle_rmse = sqrt(mean(static$oracle_error^2)),
    mean_seconds = mean(static$elapsed))
  for (scale in c("h", "natural")) {
    proposed <- if (scale == "h") online$bma_error else online$natural_error
    comparator <- if (scale == "h") static$bma_error else static$natural_error
    values <- bootstrap_ratio(proposed, comparator)
    static_comparisons[[length(static_comparisons) + 1]] <- data.frame(scenario = scenario,
      true_model = static$true_model[1], scale = scale,
      reduction = values[1], lower = values[2], upper = values[3],
      correct_difference = mean(online$correct) - mean(static$correct),
      reliability_rmse = sqrt(mean(proposed^2)), static_rmse = sqrt(mean(comparator^2)))
  }
}
static_summary <- do.call(rbind, static_summary)
static_comparisons <- do.call(rbind, static_comparisons)
write.csv(static_summary, "reliability-oriented-design/output/static_reliability_summary.csv", row.names = FALSE)
write.csv(static_comparisons, "reliability-oriented-design/output/static_reliability_comparisons.csv", row.names = FALSE)

monotone <- read.csv("reliability-oriented-design/output/confirmatory_monotone_true_4.csv")
static <- read.csv("reliability-oriented-design/output/staticreliability_monotone_true_4.csv")
monotone <- rbind(monotone, static[, intersect(names(monotone), names(static))])
monotone$natural_error <- natural_errors(monotone, "Monotone", 4)
monotone_summary <- do.call(rbind, lapply(split(monotone, monotone$policy), function(x) {
  data.frame(policy = x$policy[1], replicates = nrow(x), correct_rate = mean(x$correct),
    h_bias = mean(x$bma_error), h_rmse = sqrt(mean(x$bma_error^2)),
    natural_rmse = sqrt(mean(x$natural_error^2)), oracle_rmse = sqrt(mean(x$oracle_error^2)),
    mean_seconds = mean(x$elapsed))
}))
write.csv(monotone_summary, "reliability-oriented-design/output/monotone_summary.csv", row.names = FALSE)
online <- monotone[monotone$policy == "Reliability", ]
monotone_comparisons <- list()
for (baseline in c("Entropy", "Cyclic", "Static", "Static-Reliability")) {
  comparator <- monotone[monotone$policy == baseline, ]
  for (scale in c("h", "natural")) {
    proposed <- if (scale == "h") online$bma_error else online$natural_error
    reference <- if (scale == "h") comparator$bma_error else comparator$natural_error
    values <- bootstrap_ratio(proposed, reference)
    monotone_comparisons[[length(monotone_comparisons) + 1]] <- data.frame(
      baseline = baseline, scale = scale, reduction = values[1], lower = values[2],
      upper = values[3], correct_difference = mean(online$correct) - mean(comparator$correct))
  }
}
monotone_comparisons <- do.call(rbind, monotone_comparisons)
write.csv(monotone_comparisons, "reliability-oriented-design/output/monotone_comparisons.csv", row.names = FALSE)
print(static_comparisons, row.names = FALSE)
print(monotone_summary, row.names = FALSE)
print(monotone_comparisons, row.names = FALSE)
