# Simulation and Basic Inferential Data Analysis

This project has two parts:

1. A simulation study of the exponential distribution and the Central Limit Theorem.
2. Basic exploratory and inferential analysis of the `ToothGrowth` data set.

## Deliverables

- `reports/Simulation_Report.pdf`: simulation report, within the requested page limit.
- `reports/ToothGrowth_Report.pdf`: inferential analysis report, within the requested page limit.
- `reports/Simulation_Report.Rmd` and `reports/ToothGrowth_Report.Rmd`: reproducible report source.
- `scripts/run_analysis.R`: generates the numerical outputs and figures.
- `figures/`: figures used by the reports.
- `data/`: generated summary tables and results.

## Reproduce

Run from the repository root:

```r
source("scripts/run_analysis.R")
```

The script uses base R only, fixes the random seed, and writes all figures and summary outputs to `figures/` and `data/`.

## Scope and assumptions

The exponential simulation uses `lambda = 0.2`, sample size 40, and 1,000 simulated sample means. The ToothGrowth comparisons use two-sided Welch t-tests and 95% confidence intervals. Interpretations assume independent observations, a suitable quantitative response, and approximate normality of the relevant group distributions; Welch's method does not require equal variances.
