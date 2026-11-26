source("reliability-oriented-design/R/model_discrimination.R")
set.seed(20261121)

for (family in c("Weibull", "Lognormal")) {
  for (relation in c("Linear", "Quadratic")) {
    for (iteration in 1:100) {
      theta <- if (relation == "Linear") c(7, -1, log(0.65)) else c(7, -1, -0.35, log(0.65))
      theta <- theta + rnorm(length(theta), sd = 0.1)
      x <- runif(1, -2, 0)
      time <- exp(runif(1, log(100), log(3000)))
      transformed <- target_cloglog(theta, family, relation, x, time)
      direct <- log(-log(1 - failure_cdf(time, theta, family, relation, x)))
      stopifnot(abs(transformed - direct) < 1e-7 * (1 + abs(transformed)))
    }
  }
}

for (z in c(-100, -20, -10, -8, 8, 20, 100)) {
  approximation <- normal_log_survival(z)
  stopifnot(is.finite(approximation), approximation <= 0)
  transformed <- target_cloglog(c(0, -1, 0), "Lognormal", "Linear", z, time = 1)
  if (z < -8) {
    log_failure <- pnorm(z, log.p = TRUE)
    direct <- if (z >= -20) log(-log1p(-exp(log_failure))) else log_failure
  } else if (z == 100) {
    direct <- log(-approximation)
  } else {
    direct <- log(-pnorm(z, lower.tail = FALSE, log.p = TRUE))
  }
  stopifnot(is.finite(transformed),
            abs(transformed - direct) < 1e-6 * (1 + abs(direct)))
}

state <- initialize_state(particles_per_model = 40)
for (m in seq_along(state$weights)) {
  weights <- seq_along(state$weights[[m]])^2
  state$weights[[m]] <- weights / sum(weights)
}
state$model_weights <- c(0.1, 0.2, 0.3, 0.4)
targets <- target_values(state)
x <- -0.5
time <- 1000
n <- 12
conditional <- outcome_probabilities(state, x, time, n)
log_likelihoods <- outcome_log_likelihoods(state, x, time, n)
direct_conditional <- vapply(seq_along(log_likelihoods), function(m) {
  as.numeric(exp(log_likelihoods[[m]]) %*% state$weights[[m]])
}, numeric(n + 1))
stopifnot(max(abs(conditional - direct_conditional)) < 1e-10,
          max(abs(colSums(conditional) - 1)) < 1e-10)

moments <- vapply(seq_along(targets), function(m) {
  average <- sum(state$weights[[m]] * targets[[m]])
  c(average, sum(state$weights[[m]] * (targets[[m]] - average)^2))
}, numeric(2))
bma_mean <- sum(state$model_weights * moments[1, ])
within <- sum(state$model_weights * moments[2, ])
between <- sum(state$model_weights * (moments[1, ] - bma_mean)^2)
current_variance <- within + between
stopifnot(abs(current_variance - bma_variance(state, targets)) < 1e-10)

expected <- 0
mean_reduction <- 0
predictive_mean <- 0
for (y in 0:n) {
  marginal <- sum(state$model_weights * conditional[y + 1, ])
  posterior_models <- state$model_weights * conditional[y + 1, ] / marginal
  means <- numeric(length(targets))
  variances <- numeric(length(targets))
  for (m in seq_along(targets)) {
    weights <- normalize_log_weights(log(state$weights[[m]]) +
                                       log_likelihoods[[m]][y + 1, ])
    means[m] <- sum(weights * targets[[m]])
    variances[m] <- sum(weights * (targets[[m]] - means[m])^2)
  }
  overall <- sum(posterior_models * means)
  expected <- expected + marginal * (sum(posterior_models *
    (variances + means^2)) - overall^2)
  mean_reduction <- mean_reduction + marginal * (overall - bma_mean)^2
  predictive_mean <- predictive_mean + marginal * overall
}
utility <- expected_bma_variance(state, x, time, n, targets)
stopifnot(abs(expected - utility) < 1e-10,
          abs(predictive_mean - bma_mean) < 1e-10,
          abs(utility - (current_variance - mean_reduction)) < 1e-10,
          utility >= -1e-10, utility <= current_variance + 1e-10)

observed <- 3
updated <- update_state(state, x, time, n, observed, jitter = 0)
direct_joint <- state$model_weights * direct_conditional[observed + 1, ]
stopifnot(max(abs(updated$model_weights - direct_joint / sum(direct_joint))) < 1e-10)

truth <- prior_for_spec(model_specs[1, ])$mean
paired <- lapply(c("Entropy", "Cyclic", "Static", "Reliability"), function(policy) {
  run_policy(policy, 1, truth, particles_per_model = 40, batch_size = 12,
             max_batches = 8, seed = 9917)
})
warmup <- lapply(paired, function(x) x$history[1:6, c("stress", "time", "failures")])
for (i in 2:length(warmup)) {
  stopifnot(identical(warmup[[1]], warmup[[i]]), is.finite(paired[[i]]$bma_estimate))
}
cat("Target transformation, nonuniform-weight probability accounting, predictive normalization, mean recovery, variance identities, direct Bayes updating, and paired warmup passed.\n")
