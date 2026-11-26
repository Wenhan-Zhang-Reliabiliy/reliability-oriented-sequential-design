source("reliability-oriented-design/R/model_discrimination.R")
scenario_name <- Sys.getenv("PAPER2_SCENARIO", "Sparse")
true_index <- as.integer(Sys.getenv("PAPER2_TRUE_MODEL", "3"))
replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
time_budget <- as.numeric(Sys.getenv("PAPER2_TIME_BUDGET", "13000"))
scenario <- switch(scenario_name,
  Sparse = list(true_alpha = log(1800), prior_alpha = log(1800), seed = 51000),
  Offset = list(true_alpha = log(1200), prior_alpha = log(1600), seed = 61000),
  stop("Time-budget scenarios are Sparse and Offset")
)
true_theta <- prior_for_spec(model_specs[true_index, ], alpha = scenario$true_alpha)$mean
stem <- paste0("timebudget_", tolower(scenario_name), "_true_", true_index,
               "_t", time_budget)
path <- paste0("reliability-oriented-design/output/", stem, ".csv")
completed <- if (file.exists(path)) read.csv(path) else data.frame()
first <- if (nrow(completed)) max(completed$replicate) + 1L else 1L
if (first <= replicates) for (replicate in first:replicates) {
  seed <- scenario$seed + 1000 * true_index + replicate
  set.seed(seed + 500000)
  uniforms <- matrix(runif(23 * 12), nrow = 23)
  rows <- lapply(c("Entropy", "Reliability"), function(policy) {
    result <- run_policy(policy, true_index, true_theta,
      particles_per_model = 800, batch_size = 12, max_batches = 23,
      seed = seed, prior_alpha = scenario$prior_alpha, jitter = 0.01,
      uniforms = uniforms, time_budget = time_budget)
    data.frame(scenario = scenario_name, true_index = true_index,
      true_model = result$true_model, time_budget = time_budget,
      policy = policy, replicate = replicate, correct = result$correct,
      true_probability = result$true_probability,
      bma_error = result$bma_estimate - result$truth,
      batches = result$batches, total_time = result$total_time,
      failures = sum(result$history$failures),
      resample_count = result$resample_count, min_pre_ess = result$min_pre_ess,
      elapsed = result$elapsed)
  })
  completed <- rbind(completed, do.call(rbind, rows))
  if (replicate %% 25 == 0 || replicate == replicates) {
    write.csv(completed, path, row.names = FALSE)
    cat(stem, replicate, "of", replicates, format(Sys.time()), "\n")
    flush.console()
  }
}
final <- read.csv(path)
stopifnot(nrow(final) == 2 * replicates, all(table(final$policy) == replicates),
          all(is.finite(final$bma_error)), all(final$total_time <= time_budget))
writeLines(c(paste("time_budget", time_budget), paste("replicates", replicates),
  "particles 800", "jitter 0.01", "maximum_batches 23"),
  paste0("reliability-oriented-design/output/", stem, "_config.txt"))
cat("Finished", stem, "at", format(Sys.time()), "\n")
