replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
Sys.setenv(PAPER2_REPLICATES = replicates)
dir.create("paper2/manuscript", recursive = TRUE, showWarnings = FALSE)
Sys.unsetenv(c("PAPER2_SCENARIOS", "PAPER2_OUTPUT_TAG", "PAPER2_POLICIES",
               "PAPER2_OUTPUT_PREFIX", "PAPER2_SCENARIO", "PAPER2_TRUE_MODEL"))
source("paper2/R/validate_numerics.R")
for (scenario in c("Baseline", "Sparse", "Offset")) {
  Sys.setenv(PAPER2_SCENARIO = scenario)
  for (index in 1:4) {
    Sys.setenv(PAPER2_TRUE_MODEL = index)
    source("paper2/R/run_confirmatory_cell.R")
  }
}
source("paper2/R/summarize_confirmatory.R")
source("paper2/R/analyze_diagnostics.R")
source("paper2/R/analyze_secondary_outcomes.R")
source("paper2/R/validate_case_numerics.R")
source("paper2/R/case_voltage.R")
source("paper2/R/plot_voltage_case.R")
source("paper2/R/make_confirmatory_tables.R")
source("paper2/R/plot_confirmatory.R")
source("paper2/R/run_new_experiments.R")
source("paper2/R/run_robustness_all.R")
source("paper2/R/offline_posterior_validation.R")
source("paper2/R/make_offline_validation_table.R")
source("paper2/R/audit_manuscript_claims.R")
writeLines(capture.output(sessionInfo()), "paper2/output/session_info.txt")
