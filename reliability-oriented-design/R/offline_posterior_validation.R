source("reliability-oriented-design/R/model_discrimination.R")

hermite_standard_normal <- function(n) {
  jacobian <- matrix(0, n, n)
  off_diagonal <- sqrt(seq_len(n - 1) / 2)
  jacobian[cbind(seq_len(n - 1), 2:n)] <- off_diagonal
  jacobian[cbind(2:n, seq_len(n - 1))] <- off_diagonal
  decomposition <- eigen(jacobian, symmetric = TRUE)
  list(x = sqrt(2) * decomposition$values,
       w = decomposition$vectors[1, ]^2)
}

quadrature_prior <- function(spec, nodes, alpha) {
  prior <- prior_for_spec(spec, alpha = alpha)
  rule <- hermite_standard_normal(nodes)
  indices <- expand.grid(rep(list(seq_len(nodes)), length(prior$mean)))
  particles <- matrix(NA_real_, nrow(indices), length(prior$mean))
  log_weights <- rep(0, nrow(indices))
  for (j in seq_along(prior$mean)) {
    index <- indices[[j]]
    particles[, j] <- prior$mean[j] + prior$sd[j] * rule$x[index]
    log_weights <- log_weights + log(rule$w[index])
  }
  weights <- normalize_log_weights(log_weights)
  stopifnot(abs(sum(weights * rule$x[indices[[1]]])) < 1e-10,
            abs(sum(weights * rule$x[indices[[1]]]^2) - 1) < 1e-10)
  list(particles = particles, weights = weights)
}

reference_prior <- function(nodes, alpha) {
  states <- lapply(seq_len(nrow(model_specs)), function(m) {
    quadrature_prior(model_specs[m, ], nodes, alpha)
  })
  list(particles = lapply(states, `[[`, "particles"),
       weights = lapply(states, `[[`, "weights"), model_weights = rep(0.25, 4))
}

update_reference <- function(state, x, time, observed) {
  log_likelihoods <- outcome_log_likelihoods(state, x, time, 12)
  log_evidence <- vapply(seq_along(log_likelihoods), function(m) {
    joint <- log(state$weights[[m]]) + log_likelihoods[[m]][observed + 1, ]
    max(joint) + log(sum(exp(joint - max(joint))))
  }, numeric(1))
  state$model_weights <- normalize_log_weights(log(state$model_weights) + log_evidence)
  for (m in seq_along(log_likelihoods)) {
    state$weights[[m]] <- normalize_log_weights(log(state$weights[[m]]) +
      log_likelihoods[[m]][observed + 1, ])
  }
  state
}

target_summary <- function(state) {
  targets <- target_values(state)
  moments <- vapply(seq_along(targets), function(m) {
    average <- sum(state$weights[[m]] * targets[[m]])
    variance <- sum(state$weights[[m]] * (targets[[m]] - average)^2)
    c(average, variance)
  }, numeric(2))
  average <- sum(state$model_weights * moments[1, ])
  within <- sum(state$model_weights * moments[2, ])
  between <- sum(state$model_weights * (moments[1, ] - average)^2)
  list(average = average, within = within, between = between, total = within + between)
}

reference_candidates <- function(state) {
  designs <- expand.grid(stress = c(0, -0.5, -1), time = c(500, 1000))
  targets <- target_values(state)
  designs$utility <- vapply(seq_len(nrow(designs)), function(index) {
    expected_bma_variance(state, designs$stress[index], designs$time[index], 12, targets)
  }, numeric(1))
  designs
}

candidate_diagnostics <- function(state, candidates) {
  targets <- target_values(state)
  current <- target_summary(state)
  rows <- lapply(seq_len(nrow(candidates)), function(index) {
    x <- candidates$stress[index]
    time <- candidates$time[index]
    conditional <- outcome_probabilities(state, x, time, 12)
    marginal <- as.numeric(conditional %*% state$model_weights)
    likelihoods <- outcome_log_likelihoods(state, x, time, 12)
    means <- matrix(NA_real_, 13, length(likelihoods))
    for (m in seq_along(likelihoods)) {
      row_max <- apply(likelihoods[[m]], 1, max)
      unnormalized <- sweep(exp(likelihoods[[m]] - row_max), 2, state$weights[[m]], "*")
      means[, m] <- as.numeric(unnormalized %*% targets[[m]]) / rowSums(unnormalized)
    }
    future_mean <- vapply(seq_len(13), function(y) {
      posterior_models <- state$model_weights * conditional[y, ] / marginal[y]
      sum(posterior_models * means[y, ])
    }, numeric(1))
    identity_utility <- current$total - sum(marginal * (future_mean - current$average)^2)
    data.frame(stress = x, time = time, utility = candidates$utility[index],
      current_variance = current$total, identity_utility = identity_utility,
      marginal_probability_sum = sum(marginal),
      max_conditional_probability_sum_error = max(abs(colSums(conditional) - 1)),
      mean_recovery_error = sum(marginal * future_mean) - current$average)
  })
  diagnostics <- do.call(rbind, rows)
  stopifnot(max(abs(diagnostics$marginal_probability_sum - 1)) < 1e-8,
            max(diagnostics$max_conditional_probability_sum_error) < 1e-8,
            max(abs(diagnostics$mean_recovery_error)) < 1e-8,
            max(abs(diagnostics$utility - diagnostics$identity_utility)) < 1e-8,
            all(diagnostics$utility >= -1e-8),
            all(diagnostics$utility <= diagnostics$current_variance + 1e-8))
  diagnostics
}

record_diagnostics <- function(scenario, order, batch, candidates) {
  diagnostics <- candidate_diagnostics(candidates$state, candidates$candidates)
  data.frame(scenario = scenario$name, true_model = model_specs$model[scenario$index],
    order = order, batch = batch, diagnostics)
}

scenarios <- list(
  list(name = "Baseline", index = 4, alpha = log(1200), prior_alpha = log(1200), seed = 20261116),
  list(name = "Sparse", index = 3, alpha = log(1800), prior_alpha = log(1800), seed = 51000),
  list(name = "Offset", index = 4, alpha = log(1200), prior_alpha = log(1600), seed = 61000)
)

outputs <- list()
convergence <- list()
convergence_details <- list()
high_order_details <- list()
diagnostic_details <- list()
for (scenario in scenarios) {
  seed <- scenario$seed + 1000 * scenario$index + 1
  theta <- prior_for_spec(model_specs[scenario$index, ], alpha = scenario$alpha)$mean
  online <- run_policy("Reliability", scenario$index, theta, particles_per_model = 800,
    batch_size = 12, max_batches = 18, seed = seed, prior_alpha = scenario$prior_alpha,
    stop_probability = 1)
  history <- online$history

  set.seed(seed)
  online_state <- initialize_state(800, alpha = scenario$prior_alpha)
  invisible(matrix(runif(18 * 12), nrow = 18))
  online_rng <- .Random.seed
  set.seed(seed)
  online_3200_state <- initialize_state(3200, alpha = scenario$prior_alpha)
  invisible(matrix(runif(18 * 12), nrow = 18))
  online_3200_rng <- .Random.seed
  reference <- reference_prior(12, scenario$prior_alpha)
  for (batch in seq_len(nrow(history))) {
    .Random.seed <- online_rng
    online_state <- update_state(online_state, history$stress[batch], history$time[batch],
                                 12, history$failures[batch])
    online_rng <- .Random.seed
    .Random.seed <- online_3200_rng
    online_3200_state <- update_state(online_3200_state, history$stress[batch], history$time[batch],
                                      12, history$failures[batch])
    online_3200_rng <- .Random.seed
    online_moments <- target_summary(online_state)
    online_3200_moments <- target_summary(online_3200_state)
    reference <- update_reference(reference, history$stress[batch], history$time[batch],
                                  history$failures[batch])
    reference_moments <- target_summary(reference)
    candidates <- reference_candidates(reference)
    recommended <- candidates[which.min(candidates$utility), ]
    candidates_3200 <- reference_candidates(online_3200_state)
    recommended_3200 <- candidates_3200[which.min(candidates_3200$utility), ]
    actual_next <- if (batch < nrow(history)) history[batch + 1, ] else NULL
    targets <- target_values(reference)
    best_utility <- min(candidates$utility)
    actual_utility <- if (is.null(actual_next)) NA_real_ else
      expected_bma_variance(reference, actual_next$stress, actual_next$time, 12, targets)
    utility_3200 <- expected_bma_variance(reference, recommended_3200$stress,
                                          recommended_3200$time, 12, targets)
    output <- data.frame(scenario = scenario$name,
      true_model = model_specs$model[scenario$index], batch = batch,
      online_h = online_moments$average, reference_h = reference_moments$average,
      online_3200_h = online_3200_moments$average,
      online_variance = online_moments$total, reference_variance = reference_moments$total,
      actual_next_stress = if (is.null(actual_next)) NA_real_ else actual_next$stress,
      actual_next_time = if (is.null(actual_next)) NA_real_ else actual_next$time,
      reference_next_stress = recommended$stress, reference_next_time = recommended$time,
      particle_3200_next_stress = recommended_3200$stress,
      particle_3200_next_time = recommended_3200$time,
      best_utility = best_utility, actual_utility = actual_utility,
      relative_regret = (actual_utility - best_utility) / max(abs(best_utility), 1e-12),
      relative_regret_3200 = (utility_3200 - best_utility) / max(abs(best_utility), 1e-12),
      reference_min_ess = min(vapply(reference$weights, function(w) 1 / sum(w^2), numeric(1))))
    for (m in seq_len(nrow(model_specs))) {
      output[[paste0("online_probability_", m)]] <- online_state$model_weights[m]
      output[[paste0("online_3200_probability_", m)]] <- online_3200_state$model_weights[m]
      output[[paste0("reference_probability_", m)]] <- reference$model_weights[m]
    }
    outputs[[length(outputs) + 1]] <- output
    if (batch >= 6 && batch < nrow(history)) {
      diagnostic_details[[length(diagnostic_details) + 1]] <- record_diagnostics(
        scenario, 12, batch, list(state = reference, candidates = candidates))
    }
  }
  reference_14 <- reference_prior(14, scenario$prior_alpha)
  for (batch in seq_len(nrow(history))) {
    reference_14 <- update_reference(reference_14, history$stress[batch], history$time[batch],
                                     history$failures[batch])
    candidates <- reference_candidates(reference_14)
    recommended <- candidates[which.min(candidates$utility), ]
    convergence_details[[length(convergence_details) + 1]] <- data.frame(
      scenario = scenario$name, true_model = model_specs$model[scenario$index],
      batch = batch, reference_14_next_stress = recommended$stress,
      reference_14_next_time = recommended$time, utility_14 = recommended$utility)
    if (batch >= 6 && batch < nrow(history)) {
      diagnostic_details[[length(diagnostic_details) + 1]] <- record_diagnostics(
        scenario, 14, batch, list(state = reference_14, candidates = candidates))
    }
  }
  final_14 <- target_summary(reference_14)
  reference_18 <- reference_prior(18, scenario$prior_alpha)
  for (batch in seq_len(nrow(history))) {
    reference_18 <- update_reference(reference_18, history$stress[batch], history$time[batch],
                                     history$failures[batch])
    candidates <- reference_candidates(reference_18)
    recommended <- candidates[which.min(candidates$utility), ]
    high_order_details[[length(high_order_details) + 1]] <- data.frame(
      scenario = scenario$name, true_model = model_specs$model[scenario$index],
      batch = batch, reference_18_next_stress = recommended$stress,
      reference_18_next_time = recommended$time, utility_18 = recommended$utility)
    if (batch >= 6 && batch < nrow(history)) {
      diagnostic_details[[length(diagnostic_details) + 1]] <- record_diagnostics(
        scenario, 18, batch, list(state = reference_18, candidates = candidates))
    }
  }
  final_18 <- target_summary(reference_18)
  convergence[[length(convergence) + 1]] <- data.frame(scenario = scenario$name,
    true_model = model_specs$model[scenario$index],
    h_difference_12_14 = final_14$average - reference_moments$average,
    variance_difference_12_14 = final_14$total - reference_moments$total,
    max_model_probability_difference = max(abs(reference_14$model_weights -
                                                 reference$model_weights)),
    h_difference_14_18 = final_18$average - final_14$average,
    variance_difference_14_18 = final_18$total - final_14$total)
  cat("Finished offline path", scenario$name, "at", format(Sys.time()), "\n")
  flush.console()
}
outputs <- do.call(rbind, outputs)
write.csv(outputs, "reliability-oriented-design/output/offline_posterior_validation.csv", row.names = FALSE)
convergence <- do.call(rbind, convergence)
write.csv(convergence, "reliability-oriented-design/output/quadrature_convergence.csv", row.names = FALSE)
outputs$design_agreement <- outputs$actual_next_stress == outputs$reference_next_stress &
  outputs$actual_next_time == outputs$reference_next_time
outputs$design_agreement_3200 <- outputs$particle_3200_next_stress == outputs$reference_next_stress &
  outputs$particle_3200_next_time == outputs$reference_next_time
write.csv(do.call(rbind, convergence_details),
  "reliability-oriented-design/output/quadrature_convergence_details.csv", row.names = FALSE)
write.csv(do.call(rbind, high_order_details),
  "reliability-oriented-design/output/quadrature_high_order_details.csv", row.names = FALSE)
write.csv(do.call(rbind, diagnostic_details),
  "reliability-oriented-design/output/quadrature_candidate_diagnostics.csv", row.names = FALSE)
source("reliability-oriented-design/R/summarize_offline_adaptive.R")
summary <- do.call(rbind, lapply(split(outputs, list(outputs$scenario, outputs$true_model),
                                      drop = TRUE), function(x) {
  adaptive <- x$batch >= 6 & x$batch < 18
  z <- x[adaptive, ]
  probability_difference <- vapply(seq_len(nrow(z)), function(row) {
    max(abs(as.numeric(z[row, paste0("online_probability_", 1:4)]) -
              as.numeric(z[row, paste0("reference_probability_", 1:4)])))
  }, numeric(1))
  probability_difference_3200 <- vapply(seq_len(nrow(z)), function(row) {
    max(abs(as.numeric(z[row, paste0("online_3200_probability_", 1:4)]) -
              as.numeric(z[row, paste0("reference_probability_", 1:4)])))
  }, numeric(1))
  data.frame(scenario = x$scenario[1], true_model = x$true_model[1],
    batches = nrow(x), max_probability_error = max(probability_difference),
    max_probability_error_3200 = max(probability_difference_3200),
    median_absolute_h_error = median(abs(z$online_h - z$reference_h)),
    median_absolute_h_error_3200 = median(abs(z$online_3200_h - z$reference_h)),
    max_absolute_h_error = max(abs(z$online_h - z$reference_h)),
    adaptive_decisions = nrow(z),
    agreement_800_count = sum(z$design_agreement, na.rm = TRUE),
    agreement_3200_count = sum(z$design_agreement_3200, na.rm = TRUE),
    design_agreement = mean(z$design_agreement, na.rm = TRUE),
    design_agreement_3200 = mean(z$design_agreement_3200, na.rm = TRUE),
    median_relative_regret = median(z$relative_regret, na.rm = TRUE),
    median_relative_regret_3200 = median(z$relative_regret_3200, na.rm = TRUE),
    max_relative_regret = max(z$relative_regret, na.rm = TRUE),
    max_relative_regret_3200 = max(z$relative_regret_3200, na.rm = TRUE))
}))
write.csv(summary, "reliability-oriented-design/output/offline_posterior_validation_summary.csv", row.names = FALSE)
print(summary, row.names = FALSE)
print(convergence, row.names = FALSE)
