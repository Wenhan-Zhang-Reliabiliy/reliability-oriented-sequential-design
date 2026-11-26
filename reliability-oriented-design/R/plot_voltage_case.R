trajectory <- read.csv("reliability-oriented-design/output/voltage_case_trajectory.csv")
distribution <- read.csv("reliability-oriented-design/output/voltage_reliability_distribution.csv")
models <- c("W-L", "W-Q", "LN-L", "LN-Q")
observations <- c("Current-status", "Exact times")
colors <- c(`W-L` = "#0072B2", `W-Q` = "#009E73",
            `LN-L` = "#D55E00", `LN-Q` = "#CC79A7")

plot_case <- function() {
  par(mfrow = c(1, 2), mar = c(4.5, 4.2, 2, 1))
  probabilities <- matrix(NA_real_, nrow = length(models), ncol = length(observations),
                          dimnames = list(models, observations))
  for (observation in observations) for (model in models) {
    probabilities[model, observation] <- trajectory$probability[
      trajectory$observation == observation & trajectory$model == model]
  }
  x <- barplot(probabilities, beside = TRUE, col = colors[models], border = NA, xaxt = "n",
               ylim = c(0, 0.45), ylab = "Posterior model probability", xlab = "")
  text(colMeans(x), par("usr")[3] - 0.022, observations, xpd = TRUE, cex = 0.9)
  abline(h = 0.25, lty = 3, col = "#999999")
  legend("topright", models, fill = colors[models], border = NA, bty = "n", cex = 0.8)

  plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "Reliability R(1000 h, 60 V)",
       ylab = "Posterior CDF")
  current <- distribution[distribution$observation == "Current-status", ]
  exact <- distribution[distribution$observation == "Exact times", ]
  lines(current$reliability, current$cdf, col = "#0072B2", lwd = 2)
  lines(exact$reliability, exact$cdf, col = "#D55E00", lwd = 2, lty = 2)
  current_case <- trajectory[trajectory$observation == "Current-status", ]
  exact_case <- trajectory[trajectory$observation == "Exact times", ]
  abline(v = current_case$bma_reliability_median[1], col = "#0072B2", lty = 3)
  abline(v = exact_case$bma_reliability_median[1], col = "#D55E00", lty = 3)
  legend("topleft", c("Current-status CDF", "Exact-time CDF", "Posterior medians"),
         col = c("#0072B2", "#D55E00", "#666666"), lty = c(1, 2, 3),
         lwd = c(2, 2, 1), bty = "n", cex = 0.8)
}
cairo_pdf("reliability-oriented-design/output/voltage_case.pdf", width = 10, height = 4.5, family = "Arial")
plot_case()
dev.off()
png("reliability-oriented-design/output/voltage_case.png", width = 10, height = 4.5, units = "in", res = 180)
plot_case()
dev.off()
