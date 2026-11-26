candidates <- read.csv("reliability-oriented-design/output/quadrature_candidate_diagnostics.csv")

best_candidates <- function(x) {
  do.call(rbind, lapply(split(x, x$batch), function(z) z[which.min(z$utility), ]))
}

top_two_gap <- function(x) {
  vapply(split(x$utility, x$batch), function(utility) {
    ordered <- sort(utility)
    (ordered[2] - ordered[1]) / max(abs(ordered[1]), 1e-12)
  }, numeric(1))
}

summarize_quadrature <- function(candidates, order) {
  summaries <- lapply(split(candidates, candidates$scenario), function(x) {
    reference <- x[x$order == 12, ]
    alternative <- x[x$order == order, ]
    stopifnot(nrow(reference) == 72, nrow(alternative) == 72)
    best_reference <- best_candidates(reference)
    best_alternative <- best_candidates(alternative)
    best_alternative <- best_alternative[match(best_reference$batch, best_alternative$batch), ]
    stopifnot(identical(best_reference$batch, best_alternative$batch))
    agreement <- best_reference$stress == best_alternative$stress &
      best_reference$time == best_alternative$time
    reference_key <- paste(best_reference$batch, best_reference$stress, best_reference$time)
    alternative_key <- paste(alternative$batch, alternative$stress, alternative$time)
    fixed <- alternative[match(reference_key, alternative_key), ]
    stopifnot(!anyNA(fixed$utility))
    relative_difference <- (best_alternative$utility - best_reference$utility) /
      pmax(abs(best_reference$utility), 1e-12)
    fixed_difference <- (fixed$utility - best_reference$utility) /
      pmax(abs(best_reference$utility), 1e-12)
    result <- data.frame(scenario = x$scenario[1], true_model = x$true_model[1],
      agreement = mean(agreement),
      median_utility_relative_difference = median(relative_difference),
      max_utility_relative_difference = max(relative_difference),
      median_fixed_design_utility_relative_difference = median(fixed_difference),
      max_fixed_design_utility_relative_difference = max(abs(fixed_difference)),
      median_top_two_relative_gap_12 = median(top_two_gap(reference)),
      median_top_two_relative_gap_alternative = median(top_two_gap(alternative)),
      max_probability_sum_error = max(abs(c(reference$marginal_probability_sum,
        alternative$marginal_probability_sum) - 1)),
      max_identity_error = max(abs(x$utility - x$identity_utility)),
      max_mean_recovery_error = max(abs(x$mean_recovery_error)))
    names(result)[3] <- paste0("design_agreement_12_", order)
    result
  })
  do.call(rbind, summaries)
}

convergence_summary <- summarize_quadrature(candidates, 14)
high_order_summary <- summarize_quadrature(candidates, 18)
write.csv(convergence_summary, "reliability-oriented-design/output/quadrature_convergence_summary.csv", row.names = FALSE)
write.csv(high_order_summary, "reliability-oriented-design/output/quadrature_high_order_summary.csv", row.names = FALSE)
print(convergence_summary, row.names = FALSE)
print(high_order_summary, row.names = FALSE)
