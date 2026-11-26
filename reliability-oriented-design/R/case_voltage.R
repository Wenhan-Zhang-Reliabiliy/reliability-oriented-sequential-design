source("reliability-oriented-design/R/model_discrimination.R")
case_seed <- as.integer(Sys.getenv("PAPER2_CASE_SEED", "20261122"))
set.seed(case_seed)
case_particles <- as.integer(Sys.getenv("PAPER2_CASE_PARTICLES", "20000"))
output_tag <- Sys.getenv("PAPER2_CASE_TAG", "")
inspection_time <- 1000

voltage <- data.frame(
  voltage = rep(c(80, 100, 120), each = 8),
  time = c(1770, 2448, 3230, 3445, 3538, 5809, 6590, 6744,
           1090, 1907, 2147, 2645, 2903, 3357, 4135, 4381,
           630, 848, 1121, 1307, 1321, 1357, 1984, 2331)
)
voltage$x <- (log(voltage$voltage) - log(120)) / (log(120) - log(80))
x_use <- (log(60) - log(120)) / (log(120) - log(80))
historical <- voltage[voltage$voltage != 120, ]
fit <- lm(log(time) ~ x, data = historical)
residual_scale <- summary(fit)$sigma

custom_state <- function(particles_per_model) {
  particles <- lapply(seq_len(nrow(model_specs)), function(m) {
    spec <- model_specs[m, ]
    sigma <- if (spec$family == "Weibull") residual_scale * sqrt(6) / pi else residual_scale
    if (spec$relation == "Linear") {
      mean <- c(coef(fit)[1], coef(fit)[2], log(sigma))
      sd <- c(1, 1, 0.5)
    } else {
      mean <- c(coef(fit)[1], coef(fit)[2], 0, log(sigma))
      sd <- c(1, 1, 1, 0.5)
    }
    draw_particles(list(mean = mean, sd = sd), particles_per_model)
  })
  for (linear in c(1, 3)) {
    quadratic <- linear + 1
    particles[[quadratic]] <- cbind(particles[[linear]][, 1:2],
                                    rnorm(particles_per_model),
                                    particles[[linear]][, 3])
  }
  list(particles = particles,
       weights = lapply(particles, function(x) rep(1 / nrow(x), nrow(x))),
       model_weights = rep(1 / length(particles), length(particles)))
}

exact_log_likelihood <- function(theta, spec, times, x) {
  sigma <- scale_value(theta, spec$relation)
  z <- (log(times) - location_mean(theta, spec$relation, x)) / sigma
  if (spec$family == "Weibull") {
    sum(z - exp(z) - log(sigma) - log(times))
  } else {
    sum(dnorm(z, log = TRUE) - log(sigma) - log(times))
  }
}

update_state_exact <- function(state, times, x) {
  log_evidence <- numeric(length(state$particles))
  for (m in seq_along(state$particles)) {
    spec <- model_specs[m, ]
    log_likelihood <- apply(state$particles[[m]], 1, exact_log_likelihood,
                            spec = spec, times = times, x = x)
    log_joint <- log(state$weights[[m]]) + log_likelihood
    log_evidence[m] <- max(log_joint) + log(sum(exp(log_joint - max(log_joint))))
    updated <- normalize_log_weights(log_joint)
    if (1 / sum(updated^2) < length(updated) / 2) {
      refreshed <- refresh_particles(state$particles[[m]], updated)
      state$particles[[m]] <- refreshed$particles
      state$weights[[m]] <- refreshed$weights
    } else {
      state$weights[[m]] <- updated
    }
  }
  state$model_weights <- normalize_log_weights(log(state$model_weights) + log_evidence)
  state
}

weighted_quantile <- function(values, weights, probabilities) {
  ordering <- order(values)
  cumulative <- cumsum(weights[ordering]) / sum(weights)
  indices <- vapply(probabilities, function(p) which(cumulative >= p)[1], integer(1))
  values[ordering][indices]
}

posterior_summary <- function(state, observation) {
  targets <- target_values(state, x_use = x_use, time = 1000)
  reliabilities <- lapply(targets, function(h) exp(-exp(h)))
  moments <- vapply(seq_along(targets), function(m) {
    h_mean <- sum(state$weights[[m]] * targets[[m]])
    h_variance <- sum(state$weights[[m]] * (targets[[m]] - h_mean)^2)
    c(h_mean, h_variance)
  }, numeric(2))
  estimates <- moments[1, ]
  bma_estimate <- sum(state$model_weights * estimates)
  within_variance <- sum(state$model_weights * moments[2, ])
  between_variance <- sum(state$model_weights * (estimates - bma_estimate)^2)
  total_variance <- within_variance + between_variance
  pooled_values <- unlist(reliabilities)
  pooled_weights <- unlist(lapply(seq_along(reliabilities), function(m) {
    state$model_weights[m] * state$weights[[m]]
  }))
  bma_quantiles <- weighted_quantile(pooled_values, pooled_weights, c(0.025, 0.5, 0.975))
  model_quantiles <- lapply(seq_along(reliabilities), function(m) {
    weighted_quantile(reliabilities[[m]], state$weights[[m]], c(0.025, 0.5, 0.975))
  })
  model_quantiles <- do.call(rbind, model_quantiles)
  data.frame(observation = observation, model = model_specs$model,
    probability = state$model_weights, estimate = estimates,
    model_reliability = vapply(seq_along(reliabilities), function(m) {
      sum(state$weights[[m]] * reliabilities[[m]])
    }, numeric(1)),
    model_reliability_lower = model_quantiles[, 1],
    model_reliability_median = model_quantiles[, 2],
    model_reliability_upper = model_quantiles[, 3],
    bma_estimate = bma_estimate,
    transformed_reliability = exp(-exp(bma_estimate)),
    bma_reliability = sum(pooled_weights * pooled_values),
    bma_reliability_lower = bma_quantiles[1],
    bma_reliability_median = bma_quantiles[2],
    bma_reliability_upper = bma_quantiles[3],
    within_variance = within_variance, between_variance = between_variance,
    total_variance = total_variance,
    between_fraction = between_variance / max(total_variance, 1e-300))
}

posterior_reliability_cdf <- function(state, observation) {
  targets <- target_values(state, x_use = x_use, time = 1000)
  reliabilities <- lapply(targets, function(h) exp(-exp(h)))
  values <- unlist(reliabilities)
  weights <- unlist(lapply(seq_along(reliabilities), function(m) {
    state$model_weights[m] * state$weights[[m]]
  }))
  grid <- seq(0, 1, length.out = 1001)
  data.frame(observation = observation, reliability = grid,
    cdf = vapply(grid, function(value) sum(weights * (values <= value)), numeric(1)))
}

initial_state <- custom_state(case_particles)
case_group <- voltage[voltage$voltage == 120, ]
failures <- sum(case_group$time <= inspection_time)
current_state <- update_state(initial_state, 0, inspection_time, nrow(case_group), failures)
current <- posterior_summary(current_state, "Current-status")
exact_state <- update_state_exact(initial_state, case_group$time, 0)
exact <- posterior_summary(exact_state, "Exact times")
trajectory <- rbind(current, exact)
write.csv(trajectory, paste0("reliability-oriented-design/output/voltage_case_trajectory", output_tag, ".csv"),
          row.names = FALSE)
distribution <- rbind(posterior_reliability_cdf(current_state, "Current-status"),
                      posterior_reliability_cdf(exact_state, "Exact times"))
write.csv(distribution, paste0("reliability-oriented-design/output/voltage_reliability_distribution", output_tag, ".csv"),
          row.names = FALSE)
metadata <- c(paste("seed", case_seed), paste("particles_per_model", case_particles),
  paste("inspection_time", inspection_time), paste("failures", failures),
  "historical_data 80 and 100 V exact times",
  "new_data 120 V current-status versus exact times under the same prior")
writeLines(metadata, paste0("reliability-oriented-design/output/voltage_case_config", output_tag, ".txt"))
print(trajectory, row.names = FALSE)
