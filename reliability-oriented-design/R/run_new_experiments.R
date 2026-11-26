Sys.setenv(PAPER2_REPLICATES = 1000)
for (scenario in c("Baseline", "Sparse", "Offset")) {
  Sys.setenv(PAPER2_SCENARIO = scenario, PAPER2_POLICIES = "Static-Reliability",
             PAPER2_OUTPUT_PREFIX = "staticreliability")
  for (index in 1:4) {
    Sys.setenv(PAPER2_TRUE_MODEL = index)
    source("reliability-oriented-design/R/run_confirmatory_cell.R")
  }
}
Sys.setenv(PAPER2_SCENARIO = "Monotone", PAPER2_TRUE_MODEL = 4,
           PAPER2_POLICIES = "Entropy,Cyclic,Static,Reliability",
           PAPER2_OUTPUT_PREFIX = "confirmatory")
source("reliability-oriented-design/R/run_confirmatory_cell.R")
Sys.setenv(PAPER2_POLICIES = "Static-Reliability",
           PAPER2_OUTPUT_PREFIX = "staticreliability")
source("reliability-oriented-design/R/run_confirmatory_cell.R")
source("reliability-oriented-design/R/summarize_new_policies.R")
source("reliability-oriented-design/R/make_new_policy_tables.R")
