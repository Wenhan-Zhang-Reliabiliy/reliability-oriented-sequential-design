replicates <- as.integer(Sys.getenv("PAPER2_REPLICATES", "1000"))
Sys.setenv(PAPER2_REPLICATES = replicates)
source("reliability-oriented-design/R/run_sensitivity_all.R")
for (scenario in c("Sparse", "Offset")) {
  Sys.setenv(PAPER2_SCENARIO = scenario,
             PAPER2_TRUE_MODEL = ifelse(scenario == "Sparse", 3, 4),
             PAPER2_TIME_BUDGET = 13000)
  source("reliability-oriented-design/R/run_time_budget_cell.R")
}
source("reliability-oriented-design/R/summarize_time_budget.R")
source("reliability-oriented-design/R/make_robustness_tables.R")
