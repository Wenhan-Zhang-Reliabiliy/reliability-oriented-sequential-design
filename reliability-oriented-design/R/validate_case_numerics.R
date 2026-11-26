source("reliability-oriented-design/R/model_discrimination.R")
expressions <- parse("reliability-oriented-design/R/case_voltage.R")
needed <- c("exact_log_likelihood", "update_state_exact", "weighted_quantile")
for (expression in expressions) {
  if (is.call(expression) && identical(expression[[1]], as.name("<-")) &&
      is.name(expression[[2]]) && as.character(expression[[2]]) %in% needed) {
    eval(expression, envir = globalenv())
  }
}

times <- c(630, 848, 1121, 1307, 1321, 1357, 1984, 2331)
set.seed(20261124)
state <- initialize_state(20)
for (m in seq_along(state$weights)) {
  weights <- rexp(length(state$weights[[m]]))
  state$weights[[m]] <- weights / sum(weights)
}
model_weights <- rexp(4)
state$model_weights <- model_weights / sum(model_weights)
log_evidence <- numeric(4)
for (m in 1:4) {
  spec <- model_specs[m, ]
  theta <- state$particles[[m]][1, ]
  sigma <- scale_value(theta, spec$relation)
  location <- location_mean(theta, spec$relation, 0)
  direct <- if (spec$family == "Weibull") {
    sum(dweibull(times, shape = 1 / sigma, scale = exp(location), log = TRUE))
  } else {
    sum(dlnorm(times, meanlog = location, sdlog = sigma, log = TRUE))
  }
  stopifnot(abs(exact_log_likelihood(theta, spec, times, 0) - direct) < 1e-10)
  log_joint <- vapply(seq_len(nrow(state$particles[[m]])), function(i) {
    exact_log_likelihood(state$particles[[m]][i, ], spec, times, 0)
  }, numeric(1)) + log(state$weights[[m]])
  log_evidence[m] <- max(log_joint) + log(sum(exp(log_joint - max(log_joint))))
}
updated <- update_state_exact(state, times, 0)
expected_models <- normalize_log_weights(log(state$model_weights) + log_evidence)
stopifnot(max(abs(updated$model_weights - expected_models)) < 1e-10)
stopifnot(weighted_quantile(c(1, 2), c(0.5, 0.5), 0.5) == 1,
          weighted_quantile(c(1, 2, 3), c(0.2, 0.3, 0.5), c(0.2, 0.5, 0.9)) == c(1, 2, 3))
cat("Exact-time likelihood, exact Bayes model updating, and weighted quantile boundaries passed.\n")
