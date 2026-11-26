summary <- read.csv("reliability-oriented-design/output/confirmatory_cell_summary.csv")
models <- c("W-L", "W-Q", "LN-L", "LN-Q")
policies <- c("Entropy", "Cyclic", "Static", "Reliability")
scenarios <- c("Baseline", "Sparse", "Offset")
colors <- c(Entropy = "#0072B2", Cyclic = "#666666",
            Static = "#CC79A7", Reliability = "#D55E00")

plot_comparison <- function() {
  par(mfrow = c(3, 2), mar = c(4.5, 4, 2.5, 1), oma = c(0, 0, 0, 0))
  for (scenario in scenarios) for (metric in c("correct_rate", "bma_rmse")) {
    values <- matrix(NA_real_, nrow = length(policies), ncol = length(models),
                     dimnames = list(policies, models))
    for (model in models) for (policy in policies) {
      values[policy, model] <- summary[[metric]][summary$scenario == scenario &
        summary$true_model == model & summary$policy == policy]
    }
    ylim <- if (metric == "correct_rate") c(0, 1) else c(0, max(values) * 1.15)
    x <- barplot(values, beside = TRUE, col = colors[policies], ylim = ylim,
      ylab = if (metric == "correct_rate") "Correct-model rate" else "RMSE of h",
      main = scenario, xaxt = "n", border = NA, cex.main = 1.1)
    grid(nx = NA, ny = NULL, col = "#E5E5E5", lty = 1)
    text(colMeans(x), par("usr")[3] - diff(par("usr")[3:4]) * 0.07, models,
         xpd = TRUE, cex = 0.85)
    if (scenario == "Baseline" && metric == "correct_rate") {
      legend("topright", policies, fill = colors[policies], border = NA, bty = "n", cex = 0.8)
    }
  }
}
cairo_pdf("reliability-oriented-design/output/confirmatory_policy_comparison.pdf", width = 10, height = 10,
          family = "Arial")
plot_comparison()
dev.off()
png("reliability-oriented-design/output/confirmatory_policy_comparison.png", width = 10, height = 10,
    units = "in", res = 180)
plot_comparison()
dev.off()
