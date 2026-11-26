replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
Sys.setenv(PAPER2_REPLICATES = replicates)
for (scenario in c("Sparse", "Offset")) {
  Sys.setenv(PAPER2_SCENARIO = scenario,
             PAPER2_TRUE_MODEL = ifelse(scenario == "Sparse", 3, 4))
  for (particles in c(800, 3200)) {
    for (jitter in c(0.01, 0)) {
      Sys.setenv(PAPER2_PARTICLES = particles, PAPER2_JITTER = jitter)
      source("reliability-oriented-design/R/run_sensitivity_cell.R")
    }
  }
}
source("reliability-oriented-design/R/summarize_sensitivity.R")
