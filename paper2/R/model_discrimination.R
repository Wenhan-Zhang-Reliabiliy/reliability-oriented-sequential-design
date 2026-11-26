model_specs <- data.frame(
  model = c("W-L", "W-Q", "LN-L", "LN-Q"),
  family = c("Weibull", "Weibull", "Lognormal", "Lognormal"),
  relation = c("Linear", "Quadratic", "Linear", "Quadratic"),
  stringsAsFactors = FALSE
)

location_mean <- function(theta, relation, x) {
  value <- theta[1] + theta[2] * x
  if (relation == "Quadratic") value <- value + theta[3] * x^2
  value
}

scale_value <- function(theta, relation) exp(theta[length(theta)])

failure_cdf <- function(time, theta, family, relation, x) {
  sigma <- scale_value(theta, relation)
  z <- (log(time) - location_mean(theta, relation, x)) / sigma
  if (family == "Weibull") -expm1(-exp(z)) else pnorm(z)
}

normal_log_survival <- function(z) {
  ifelse(z < 8,
         pnorm(z, lower.tail = FALSE, log.p = TRUE),
         {
           a <- z
           correction <- 1 - 1 / a^2 + 3 / a^4 - 15 / a^6
           dnorm(z, log = TRUE) - log(a) + log(correction)
         })
}

target_cloglog <- function(theta, family, relation, x_use, time = 1000) {
  sigma <- scale_value(theta, relation)
  if (family == "Weibull") {
    return((log(time) - location_mean(theta, relation, x_use)) / sigma)
  }
  z <- (log(time) - location_mean(theta, relation, x_use)) / sigma
  if (z < -8) {
    log_failure <- pnorm(z, log.p = TRUE)
    failure <- exp(log_failure)
    return(log_failure + log1p(failure / 2 + failure^2 / 3 + failure^3 / 4))
  }
  log(-normal_log_survival(z))
}

prior_for_spec <- function(spec, alpha = log(1200), beta = -1, gamma = -0.35,
                           weibull_sigma = 0.65) {
  sigma <- if (spec$family == "Weibull") weibull_sigma else weibull_sigma * pi / sqrt(6)
  if (spec$relation == "Linear") {
    mean <- c(alpha, beta, log(sigma))
    sd <- c(0.4, 0.3, 0.2)
  } else {
    mean <- c(alpha, beta, gamma, log(sigma))
    sd <- c(0.4, 0.3, 0.2, 0.2)
  }
  list(mean = mean, sd = sd)
}

draw_particles <- function(prior, number) {
  matrix(rnorm(number * length(prior$mean), mean = prior$mean, sd = prior$sd),
         nrow = number, byrow = TRUE)
}

initialize_state <- function(particles_per_model = 2000, alpha = log(1200),
                             weibull_sigma = 0.65) {
  particles <- lapply(seq_len(nrow(model_specs)), function(m) {
    draw_particles(prior_for_spec(model_specs[m, ], alpha = alpha,
                                  weibull_sigma = weibull_sigma), particles_per_model)
  })
  list(particles = particles,
       weights = lapply(particles, function(x) rep(1 / nrow(x), nrow(x))),
       model_weights = rep(1 / length(particles), length(particles)))
}

outcome_log_likelihoods <- function(state, x, time, n) {
  lapply(seq_along(state$particles), function(m) {
    spec <- model_specs[m, ]
    theta <- state$particles[[m]]
    probability <- apply(theta, 1, failure_cdf, time = time,
                         family = spec$family, relation = spec$relation, x = x)
    probability <- pmin(1 - 1e-10, pmax(1e-10, probability))
    vapply(probability, function(p) dbinom(0:n, size = n, prob = p, log = TRUE),
           numeric(n + 1))
  })
}

normalize_log_weights <- function(log_weights) {
  shifted <- log_weights - max(log_weights)
  weights <- exp(shifted)
  weights / sum(weights)
}

outcome_probabilities <- function(state, x, time, n) {
  log_likelihoods <- outcome_log_likelihoods(state, x, time, n)
  probabilities <- vapply(seq_along(log_likelihoods), function(m) {
    log_parameter_weights <- matrix(log(state$weights[[m]]), nrow = nrow(log_likelihoods[[m]]),
                                    ncol = ncol(log_likelihoods[[m]]), byrow = TRUE)
    log_joint <- log_likelihoods[[m]] + log_parameter_weights
    vapply(seq_len(n + 1), function(y) {
      max_value <- max(log_joint[y, ])
      max_value + log(sum(exp(log_joint[y, ] - max_value)))
    }, numeric(1))
  }, numeric(n + 1))
  probabilities <- exp(probabilities)
  pmax(probabilities, 1e-300)
}

entropy <- function(weights) {
  weights <- weights[weights > 0]
  -sum(weights * log(weights))
}

expected_information_gain <- function(state, x, time, n) {
  conditional <- outcome_probabilities(state, x, time, n)
  joint <- sweep(conditional, 2, state$model_weights, "*")
  marginal <- rowSums(joint)
  posterior <- joint / marginal
  current_entropy <- entropy(state$model_weights)
  future_entropy <- sum(vapply(seq_len(n + 1), function(y) {
    marginal[y] * entropy(posterior[y, ])
  }, numeric(1)))
  current_entropy - future_entropy
}

systematic_indices <- function(weights) {
  number <- length(weights)
  points <- (runif(1) + seq_len(number) - 1) / number
  findInterval(points, cumsum(weights)) + 1
}

refresh_particles <- function(particles, weights, jitter = 0.01) {
  indices <- systematic_indices(weights)
  sampled <- particles[indices, , drop = FALSE]
  covariance <- cov.wt(particles, wt = weights, method = "ML")$cov
  if (any(!is.finite(covariance))) return(list(particles = sampled,
                                               weights = rep(1 / nrow(sampled), nrow(sampled))))
  root <- tryCatch(chol(covariance), error = function(e) NULL)
  if (!is.null(root) && jitter > 0) {
    sampled <- sampled + matrix(rnorm(length(sampled)), nrow = nrow(sampled)) %*%
      (jitter * root)
  }
  list(particles = sampled, weights = rep(1 / nrow(sampled), nrow(sampled)))
}

update_state <- function(state, x, time, n, observed, jitter = 0.01) {
  if (is.null(state$resample_count)) state$resample_count <- rep(0, length(state$particles))
  if (is.null(state$pre_ess)) state$pre_ess <- numeric()
  conditional <- outcome_probabilities(state, x, time, n)
  joint <- conditional[observed + 1, ] * state$model_weights
  state$model_weights <- joint / sum(joint)
  log_likelihoods <- outcome_log_likelihoods(state, x, time, n)
  for (m in seq_along(state$particles)) {
    updated <- normalize_log_weights(log(state$weights[[m]]) +
                                       log_likelihoods[[m]][observed + 1, ])
    state$pre_ess <- c(state$pre_ess, 1 / sum(updated^2))
    if (1 / sum(updated^2) < length(updated) / 2) {
      refreshed <- refresh_particles(state$particles[[m]], updated, jitter = jitter)
      state$particles[[m]] <- refreshed$particles
      state$weights[[m]] <- refreshed$weights
      state$resample_count[m] <- state$resample_count[m] + 1
    } else {
      state$weights[[m]] <- updated
    }
  }
  state
}

target_values <- function(state, x_use = -1.5, time = 1000) {
  lapply(seq_along(state$particles), function(m) {
    spec <- model_specs[m, ]
    apply(state$particles[[m]], 1, target_cloglog,
          family = spec$family, relation = spec$relation, x_use = x_use, time = time)
  })
}

bma_variance <- function(state, targets) {
  moments <- vapply(seq_along(targets), function(m) {
    mean <- sum(state$weights[[m]] * targets[[m]])
    variance <- sum(state$weights[[m]] * (targets[[m]] - mean)^2)
    c(mean, variance)
  }, numeric(2))
  overall_mean <- sum(state$model_weights * moments[1, ])
  max(0, sum(state$model_weights * (moments[2, ] + moments[1, ]^2)) - overall_mean^2)
}

expected_bma_variance <- function(state, x, time, n, targets) {
  log_likelihoods <- outcome_log_likelihoods(state, x, time, n)
  conditional <- outcome_probabilities(state, x, time, n)
  marginal <- as.numeric(conditional %*% state$model_weights)
  means <- matrix(NA_real_, nrow = n + 1, ncol = length(log_likelihoods))
  variances <- matrix(NA_real_, nrow = n + 1, ncol = length(log_likelihoods))
  for (m in seq_along(log_likelihoods)) {
    row_max <- apply(log_likelihoods[[m]], 1, max)
    unnormalized <- sweep(exp(log_likelihoods[[m]] - row_max), 2,
                          state$weights[[m]], "*")
    normalizers <- rowSums(unnormalized)
    means[, m] <- as.numeric(unnormalized %*% targets[[m]]) / normalizers
    second_moments <- as.numeric(unnormalized %*% (targets[[m]]^2)) / normalizers
    variances[, m] <- pmax(0, second_moments - means[, m]^2)
  }
  sum(vapply(seq_len(n + 1), function(y) {
    posterior_models <- state$model_weights * conditional[y, ] / marginal[y]
    overall_mean <- sum(posterior_models * means[y, ])
    within <- sum(posterior_models * variances[y, ])
    between <- sum(posterior_models * (means[y, ] - overall_mean)^2)
    marginal[y] * (within + between)
  }, numeric(1)))
}

design_metrics <- function(state, x, time, n, targets) {
  conditional <- outcome_probabilities(state, x, time, n)
  joint <- sweep(conditional, 2, state$model_weights, "*")
  marginal <- rowSums(joint)
  posterior <- joint / marginal
  information_gain <- entropy(state$model_weights) - sum(vapply(seq_len(n + 1), function(y) {
    marginal[y] * entropy(posterior[y, ])
  }, numeric(1)))
  list(information_gain = information_gain,
       expected_variance = expected_bma_variance(state, x, time, n, targets))
}

choose_design <- function(state, policy, designs, n, batch) {
  if (policy == "Cyclic") return(designs[(batch - 1) %% nrow(designs) + 1, ])
  if (policy == "Reliability") {
    targets <- target_values(state)
    variances <- vapply(seq_len(nrow(designs)), function(index) {
      expected_bma_variance(state, designs$stress[index], designs$time[index], n, targets)
    }, numeric(1))
    return(designs[which.min(variances), ])
  }
  if (policy == "Dual") {
    targets <- target_values(state)
    current_variance <- bma_variance(state, targets)
    metrics <- lapply(seq_len(nrow(designs)), function(index) {
      design_metrics(state, designs$stress[index], designs$time[index], n, targets)
    })
    gains <- vapply(metrics, `[[`, numeric(1), "information_gain")
    variances <- vapply(metrics, `[[`, numeric(1), "expected_variance")
    information_scores <- if (max(gains) > 0) gains / max(gains) else rep(0, length(gains))
    variance_reductions <- if (current_variance > 0)
      (current_variance - variances) / current_variance else rep(0, length(variances))
    model_weight <- entropy(state$model_weights) / log(length(state$model_weights))
    scores <- model_weight * information_scores + (1 - model_weight) * variance_reductions
    return(designs[which.max(scores), ])
  }
  gains <- vapply(seq_len(nrow(designs)), function(index) {
    expected_information_gain(state, designs$stress[index], designs$time[index], n)
  }, numeric(1))
  if (policy == "Entropy") return(designs[which.max(gains), ])
  if (policy %in% c("Static", "Static-Reliability")) return(attr(state, "static_design"))
  if (policy == "Uncertainty") {
    probabilities <- vapply(seq_len(nrow(designs)), function(index) {
      model_probabilities <- vapply(seq_along(state$particles), function(m) {
        spec <- model_specs[m, ]
        particle_probabilities <- apply(state$particles[[m]], 1, failure_cdf,
          time = designs$time[index], family = spec$family,
          relation = spec$relation, x = designs$stress[index])
        sum(state$weights[[m]] * particle_probabilities)
      }, numeric(1))
      sum(state$model_weights * model_probabilities)
    }, numeric(1))
    return(designs[which.max(probabilities * (1 - probabilities)), ])
  }
  stop("Unknown policy")
}

simulate_lifetime <- function(u, theta, family, relation, x) {
  sigma <- scale_value(theta, relation)
  location <- location_mean(theta, relation, x)
  if (family == "Weibull") {
    exp(location + sigma * log(-log1p(-u)))
  } else {
    exp(location + sigma * qnorm(u))
  }
}

run_policy <- function(policy, true_index, true_theta, particles_per_model = 1000,
                       stresses = c(0, -0.5, -1), times = c(500, 1000), batch_size = 12,
                       max_batches = 12, seed = 1, stop_probability = 0.95,
                       prior_alpha = log(1200), prior_weibull_sigma = 0.65,
                       jitter = 0.01, uniforms = NULL, time_budget = NULL) {
  set.seed(seed)
  started <- proc.time()[3]
  designs <- expand.grid(stress = stresses, time = times)
  state <- initialize_state(particles_per_model, alpha = prior_alpha,
                            weibull_sigma = prior_weibull_sigma)
  if (is.null(uniforms)) uniforms <- matrix(runif(max_batches * batch_size), nrow = max_batches)
  stopifnot(all(dim(uniforms) == c(max_batches, batch_size)))
  spec <- model_specs[true_index, ]
  history <- list()
  warmup <- min(nrow(designs), max_batches)
  total_time <- 0
  for (batch in seq_len(max_batches)) {
    available <- designs
    if (!is.null(time_budget)) {
      available <- designs[total_time + designs$time <= time_budget, , drop = FALSE]
      if (nrow(available) == 0) break
    }
    if (batch <= warmup) {
      design <- available[batch, ]
    } else {
      if (policy %in% c("Static", "Static-Reliability") && batch == warmup + 1) {
        if (policy == "Static") {
          gains <- vapply(seq_len(nrow(available)), function(index) {
            expected_information_gain(state, available$stress[index], available$time[index], batch_size)
          }, numeric(1))
          attr(state, "static_design") <- available[which.max(gains), ]
        } else {
          targets <- target_values(state)
          variances <- vapply(seq_len(nrow(available)), function(index) {
            expected_bma_variance(state, available$stress[index], available$time[index],
                                  batch_size, targets)
          }, numeric(1))
          attr(state, "static_design") <- available[which.min(variances), ]
        }
      }
      design <- choose_design(state, policy, available, batch_size, batch)
    }
    if (!is.null(time_budget) && total_time + design$time > time_budget) break
    lifetimes <- simulate_lifetime(uniforms[batch, ], true_theta, spec$family,
                                   spec$relation, design$stress)
    observed <- sum(lifetimes <= design$time)
    state <- update_state(state, design$stress, design$time, batch_size, observed, jitter = jitter)
    total_time <- total_time + design$time
    history[[batch]] <- data.frame(batch = batch, stress = design$stress,
                                   time = design$time, failures = observed,
                                   entropy = entropy(state$model_weights),
                                   true_probability = state$model_weights[true_index],
                                   max_probability = max(state$model_weights))
    if (batch >= max(3, warmup) && max(state$model_weights) >= stop_probability) break
  }
  targets <- target_values(state)
  moments <- vapply(seq_along(targets), function(m) {
    model_mean <- sum(state$weights[[m]] * targets[[m]])
    model_variance <- sum(state$weights[[m]] * (targets[[m]] - model_mean)^2)
    c(model_mean, model_variance)
  }, numeric(2))
  estimates <- moments[1, ]
  bma_estimate <- sum(state$model_weights * estimates)
  within_variance <- sum(state$model_weights * moments[2, ])
  between_variance <- sum(state$model_weights * (estimates - bma_estimate)^2)
  total_variance <- within_variance + between_variance
  list(policy = policy, true_model = spec$model,
       selected_model = model_specs$model[which.max(state$model_weights)],
       batches = max(history[[length(history)]]$batch, 1),
       correct = which.max(state$model_weights) == true_index,
       true_probability = state$model_weights[true_index],
       bma_estimate = bma_estimate,
       map_estimate = estimates[which.max(state$model_weights)],
       misspecified_estimate = estimates[if (true_index == 1) 2 else 1],
       oracle_estimate = estimates[true_index],
       truth = target_cloglog(true_theta, spec$family, spec$relation, -1.5, 1000),
       within_variance = within_variance, between_variance = between_variance,
       total_variance = total_variance,
       between_fraction = between_variance / max(total_variance, 1e-300),
       min_ess = min(vapply(state$weights, function(w) 1 / sum(w^2), numeric(1))),
       min_pre_ess = if (length(state$pre_ess)) min(state$pre_ess) else NA_real_,
       resample_count = sum(state$resample_count),
       total_time = total_time,
       elapsed = proc.time()[3] - started,
       history = do.call(rbind, history))
}

pilot_truth <- lapply(seq_len(nrow(model_specs)), function(m) {
  prior_for_spec(model_specs[m, ])$mean
})
