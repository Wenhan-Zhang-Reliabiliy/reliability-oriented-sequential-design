# Reliability-Oriented Sequential Design

R code, published data, saved numerical outputs, and validation scripts for:

> Wenhan Zhang and Xiaojun Zhu. *Reliability-Oriented Sequential Design for Current-Status Accelerated Life Tests under Model Uncertainty*.

Repository: <https://github.com/Wenhan-Zhang-Reliabiliy/reliability-oriented-sequential-design>

The project compares model-entropy allocation, cyclic coverage, static allocation, and direct minimization of the expected posterior variance of a Bayesian model-averaged reliability target. It separates model identification from use-stress reliability learning and examines how target-oriented gains vary with model structure, evaluation scale, and experimental budget.

This repository contains only computational materials. Manuscript sources, compiled manuscripts, internal review files, and superseded numerical archives are not included.

## Contents

- `reliability-oriented-design/R/`: simulation, sequential inference, sensitivity analysis, offline quadrature, voltage analysis, figure generation, and numerical validation.
- `reliability-oriented-design/output/`: canonical replicate-level CSV files, derived summaries, configuration files, validation output, `session_info.txt`, and the three figures used in the paper.

Saved outputs are included so that the reported numerical checks can be run without repeating the simulations.

## Requirements

The results were generated with R 4.6.2 on Windows 11. The current workflow uses base R packages; `cairo_pdf()` is used to embed figure fonts. See `reliability-oriented-design/output/session_info.txt` for the recorded session.

Run commands from the repository root.

## Validate the saved results

```bash
Rscript reliability-oriented-design/R/validate_saved_results.R
```

This entry point performs three checks without rerunning the simulations:

1. independent probability and utility identities under nonuniform particle weights;
2. exact-time likelihood, exact Bayes updating, and weighted-quantile checks for the voltage case;
3. agreement between the manuscript claims and the canonical saved outputs.

The expected final message is:

```text
Saved-result validation completed without rerunning the simulations.
```

## Full simulation

```bash
Rscript reliability-oriented-design/R/run_all.R
```

The default is 1,000 matched replicates per scenario-model cell. A complete run includes the main comparison, Static-Reliability and monotone experiments, particle and jitter sensitivity, calendar-time comparisons, voltage analyses, offline quadrature, and final numerical audits. It takes many hours and replaces generated outputs. Use a clean copy of the repository when preserving the supplied results.

Individual cells can also be run as separate processes. For example:

```bash
PAPER2_SCENARIO=Baseline PAPER2_TRUE_MODEL=4 PAPER2_REPLICATES=1000 \
  Rscript reliability-oriented-design/R/run_confirmatory_cell.R
```

On Windows, set the environment variables before calling `Rscript` using the syntax appropriate to the shell. The run scripts write checkpoints every 25 replicates and resume from the saved replicate count. Remove or move the corresponding output file before starting a fresh run.

The table-generation scripts write generated LaTeX fragments to `reliability-oriented-design/manuscript/`. That directory is created automatically and excluded from version control. No manuscript is needed to run the numerical validation.

## Numerical studies

- Four candidate models cross Weibull and lognormal lifetimes with linear and quadratic acceleration relations.
- Each batch contains 12 units and yields one current-status binomial count. Six common warmup batches precede adaptive allocation.
- The original four-policy study contains 12 scenario-model cells and 48,000 runs. Every corrected run uses all 18 batches.
- Static-Reliability separates the value of the target utility from the additional value of continual reallocation.
- A monotone lognormal-quadratic scenario checks the nonlinear gain without the original nonmonotone turning point.
- Particle sensitivity uses 800 and 3200 particles per model, with jitter 0.01 and zero.
- Calendar-time comparisons use a common 13,000 h budget and at most 23 batches.
- Offline checks use 12, 14, and 18 Gauss-Hermite nodes on the same 12 adaptive decisions in three representative paths.
- The voltage illustration compares current-status and exact-time updating under the same empirical prior.

## Numerical validation

The checks cover:

- complementary log-log transformations and stable normal-tail calculations;
- direct likelihood integration with nonuniform particle weights;
- predictive probability normalization and recovery of the current posterior mean;
- agreement between the two forms of expected posterior variance;
- direct Bayes model updating and paired warmup behavior;
- systematic resampling and particle refresh;
- inverse-CDF simulation and bootstrap matrix indexing;
- exact-time Weibull and lognormal likelihoods;
- weighted-quantile boundary behavior;
- replicate counts, finite errors, variance decomposition, and output completeness.

The offline diagnostic contains 648 candidate evaluations: three paths, three quadrature orders, 12 adaptive decisions, and six candidate conditions.

## Reproducibility correction

The current outputs were regenerated after correcting the alignment of nonuniform particle weights with likelihood columns in `outcome_probabilities()`. The weight matrix is constructed with `byrow = TRUE`. Experimental settings, random seeds, and replicate counts were unchanged.

All affected main, sensitivity, time-budget, voltage, and offline outputs were regenerated. `reliability-oriented-design/output/claim_audit.txt` records the final claim audit. Pre-correction outputs are deliberately excluded from this public repository.

## Data availability

Simulation data are generated by the R scripts. The voltage illustration uses 24 published capacitor failure times from Guangbin Yang's *Life Cycle Reliability Engineering* (2007), Example 7.3, p. 260, DOI: [10.1002/9780470117880](https://doi.org/10.1002/9780470117880). The observations are embedded in `reliability-oriented-design/R/case_voltage.R`; no external download is required.

The voltage construction assigns all eight 120 V units a predetermined inspection time of 1000 h and uses the resulting two failures among eight units for current-status updating. The exact-time comparison updates the same prior with all eight exact failure times.

## Contact

Corresponding author: Xiaojun Zhu, Xi'an Jiaotong-Liverpool University.
