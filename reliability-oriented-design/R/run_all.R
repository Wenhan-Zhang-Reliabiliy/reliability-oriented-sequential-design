replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
Sys.setenv(PAPER2_REPLICATES = replicates)
dir.create("reliability-oriented-design/manuscript", recursive = TRUE, showWarnings = FALSE)
Sys.unsetenv(c("PAPER2_SCENARIOS", "PAPER2_OUTPUT_TAG", "PAPER2_POLICIES",
               "PAPER2_OUTPUT_PREFIX", "PAPER2_SCENARIO", "PAPER2_TRUE_MODEL"))
source("reliability-oriented-design/R/validate_numerics.R")
for (scenario in c("Baseline", "Sparse", "Offset")) {
  Sys.setenv(PAPER2_SCENARIO = scenario)
  for (index in 1:4) {
    Sys.setenv(PAPER2_TRUE_MODEL = index)
    source("reliability-oriented-design/R/run_confirmatory_cell.R")
  }
}
source("reliability-oriented-design/R/summarize_confirmatory.R")
source("reliability-oriented-design/R/analyze_diagnostics.R")
source("reliability-oriented-design/R/analyze_secondary_outcomes.R")
source("reliability-oriented-design/R/validate_case_numerics.R")
source("reliability-oriented-design/R/case_voltage.R")
source("reliability-oriented-design/R/plot_voltage_case.R")
source("reliability-oriented-design/R/make_confirmatory_tables.R")
source("reliability-oriented-design/R/plot_confirmatory.R")
source("reliability-oriented-design/R/run_new_experiments.R")
source("reliability-oriented-design/R/run_robustness_all.R")
source("reliability-oriented-design/R/offline_posterior_validation.R")
source("reliability-oriented-design/R/make_offline_validation_table.R")
source("reliability-oriented-design/R/audit_manuscript_claims.R")
writeLines(capture.output(sessionInfo()), "reliability-oriented-design/output/session_info.txt")
