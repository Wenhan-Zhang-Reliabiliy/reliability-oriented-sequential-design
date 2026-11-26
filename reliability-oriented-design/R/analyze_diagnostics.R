files <- unlist(lapply(c("Baseline", "Sparse", "Offset"), function(scenario) {
  paste0("reliability-oriented-design/output/confirmatory_", tolower(scenario), "_true_", 1:4, ".csv")
}))
results <- do.call(rbind, lapply(files, read.csv))
diagnostics <- do.call(rbind, lapply(split(results,
  list(results$scenario, results$true_model, results$policy), drop = TRUE), function(x) {
  data.frame(scenario = x$scenario[1], true_model = x$true_model[1], policy = x$policy[1],
             replicates = nrow(x), bias = mean(x$bma_error),
             estimate_sd = sd(x$bma_error), full_budget_rate = mean(x$batches == 18),
             early_stops = sum(x$batches < 18))
}))
write.csv(diagnostics, "reliability-oriented-design/output/confirmatory_diagnostics.csv", row.names = FALSE)
stopifnot(sum(diagnostics$early_stops) == 0,
          sum(diagnostics$replicates * diagnostics$full_budget_rate) == 48000)
reliability <- diagnostics[diagnostics$policy == "Reliability", ]
entropy <- diagnostics[diagnostics$policy == "Entropy", ]
keys <- c("scenario", "true_model")
entropy <- entropy[match(do.call(paste, reliability[keys]), do.call(paste, entropy[keys])), ]
lnl <- reliability$true_model == "LN-L"
stopifnot(all(abs(reliability$bias[lnl]) > abs(entropy$bias[lnl])),
          all(reliability$estimate_sd[lnl] < entropy$estimate_sd[lnl]))
cat("Diagnostic audit passed: 48,000 full-budget runs; LN-L bias and dispersion claims verified.\n")
