source("reliability-oriented-design/R/model_discrimination.R")
scenario_name <- Sys.getenv("PAPER2_SCENARIO", "Sparse")
true_index <- as.integer(Sys.getenv("PAPER2_TRUE_MODEL", "3"))
particles <- as.integer(Sys.getenv("PAPER2_PARTICLES", "800"))
jitter <- as.numeric(Sys.getenv("PAPER2_JITTER", "0.01"))
replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
scenario <- switch(scenario_name,
  Sparse = list(true_alpha = log(1800), prior_alpha = log(1800), seed = 51000),
  Offset = list(true_alpha = log(1200), prior_alpha = log(1600), seed = 61000),
  stop("Sensitivity scenarios are Sparse and Offset")
)
true_theta <- prior_for_spec(model_specs[true_index, ], alpha = scenario$true_alpha)$mean
jitter_tag <- gsub(".", "p", as.character(jitter), fixed = TRUE)
stem <- paste0("sensitivity_", tolower(scenario_name), "_true_", true_index,
               "_p", particles, "_j", jitter_tag)
path <- paste0("reliability-oriented-design/output/", stem, ".csv")
completed <- if (file.exists(path)) read.csv(path) else data.frame()
first <- if (nrow(completed)) max(completed$replicate) + 1L else 1L
if (first <= replicates) for (replicate in first:replicates) {
  seed <- scenario$seed + 1000 * true_index + replicate
  set.seed(seed + 500000)
  uniforms <- matrix(runif(18 * 12), nrow = 18)
  rows <- lapply(c("Entropy", "Reliability"), function(policy) {
    result <- run_policy(policy, true_index, true_theta,
      particles_per_model = particles, batch_size = 12, max_batches = 18,
      seed = seed, prior_alpha = scenario$prior_alpha, jitter = jitter,
      uniforms = uniforms)
    design_counts <- table(paste(result$history$stress, result$history$time, sep = ":"))
    data.frame(scenario = scenario_name, true_index = true_index,
      true_model = result$true_model, particles = particles, jitter = jitter,
      policy = policy, replicate = replicate, correct = result$correct,
      true_probability = result$true_probability,
      bma_error = result$bma_estimate - result$truth,
      batches = result$batches, total_time = result$total_time,
      failures = sum(result$history$failures),
      resample_count = result$resample_count, min_pre_ess = result$min_pre_ess,
      final_min_ess = result$min_ess,
      design_counts = paste(names(design_counts), design_counts, collapse = ";"),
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
          all(is.finite(final$bma_error)))
writeLines(c(paste("particles", particles), paste("jitter", jitter),
  paste("scenario", scenario_name), paste("true_index", true_index),
  paste("replicates", replicates), "uniform_seed offset 500000"),
  paste0("reliability-oriented-design/output/", stem, "_config.txt"))
cat("Finished", stem, "at", format(Sys.time()), "\n")
