source("reliability-oriented-design/R/model_discrimination.R")

scenario_name <- Sys.getenv("PAPER2_SCENARIO", "Baseline")
true_index <- as.integer(Sys.getenv("PAPER2_TRUE_MODEL", "1"))
replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
policies <- strsplit(Sys.getenv("PAPER2_POLICIES", "Entropy,Cyclic,Static,Reliability"),
                     ",", fixed = TRUE)[[1]]
scenario <- switch(scenario_name,
  Baseline = list(true_alpha = log(1200), prior_alpha = log(1200), seed = 20261116),
  Sparse = list(true_alpha = log(1800), prior_alpha = log(1800), seed = 51000),
  Offset = list(true_alpha = log(1200), prior_alpha = log(1600), seed = 61000),
  Monotone = list(true_alpha = log(1200), prior_alpha = log(1200), seed = 81000,
                  true_gamma = -0.25),
  stop("Unknown scenario")
)
stopifnot(true_index %in% 1:4, replicates >= 1,
          all(policies %in% c("Entropy", "Cyclic", "Static", "Reliability", "Static-Reliability")))
true_theta <- prior_for_spec(model_specs[true_index, ], alpha = scenario$true_alpha)$mean
if (!is.null(scenario$true_gamma) && model_specs$relation[true_index] == "Quadratic") {
  true_theta[length(true_theta) - 1] <- scenario$true_gamma
}
output_prefix <- Sys.getenv("PAPER2_OUTPUT_PREFIX", "confirmatory")
path <- paste0("reliability-oriented-design/output/", output_prefix, "_", tolower(scenario_name),
               "_true_", true_index, ".csv")
completed <- if (file.exists(path)) read.csv(path) else data.frame()
first_replicate <- if (nrow(completed)) max(completed$replicate) + 1L else 1L
if (first_replicate <= replicates) {
  for (replicate in first_replicate:replicates) {
    rows <- lapply(policies, function(policy) {
      result <- run_policy(policy, true_index, true_theta,
                           particles_per_model = 800, batch_size = 12, max_batches = 18,
                           seed = scenario$seed + 1000 * true_index + replicate,
                           prior_alpha = scenario$prior_alpha)
      data.frame(scenario = scenario_name, true_index = true_index,
        true_model = result$true_model, policy = policy, replicate = replicate,
        selected_model = result$selected_model, batches = result$batches,
        correct = result$correct, true_probability = result$true_probability,
        bma_error = result$bma_estimate - result$truth,
        map_error = result$map_estimate - result$truth,
        misspecified_error = result$misspecified_estimate - result$truth,
        oracle_error = result$oracle_estimate - result$truth,
        within_variance = result$within_variance,
        between_variance = result$between_variance,
        total_variance = result$total_variance,
        between_fraction = result$between_fraction,
        min_ess = result$min_ess, elapsed = result$elapsed)
    })
    completed <- rbind(completed, do.call(rbind, rows))
    if (replicate %% 25 == 0 || replicate == replicates) {
      write.csv(completed, path, row.names = FALSE)
      cat(scenario_name, model_specs$model[true_index], replicate, "of", replicates,
          format(Sys.time()), "\n")
      flush.console()
    }
  }
}
final <- read.csv(path)
stopifnot(nrow(final) == replicates * length(policies),
          all(table(final$policy) == replicates),
          all(is.finite(final$bma_error)),
          max(abs(final$within_variance + final$between_variance -
                    final$total_variance)) < 1e-8)
write.csv(final, path, row.names = FALSE)
cat("Finished", scenario_name, model_specs$model[true_index], "at", format(Sys.time()), "\n")
