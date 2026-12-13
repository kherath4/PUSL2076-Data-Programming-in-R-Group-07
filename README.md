# Sector Labels vs Behaviour Clusters: Which Portfolio Survives a Crash?

**PUSL2076 Data Programming in R, Coursework C1 (Group [07])**

An R project that tests whether grouping stocks by how they actually behave (statistical
clusters) produces more crash-resistant portfolios than grouping them by official GICS sector.

---

## Contents

1. [Overview](#1-overview)
2. [Summary of Results](#2-summary-of-results)
3. [Quick Start](#3-quick-start)
4. [Requirements](#4-requirements)
5. [Script Reference](#5-script-reference)
6. [Repository Structure](#6-repository-structure)
7. [Method](#7-method)
8. [Outputs](#8-outputs)
9. [Troubleshooting](#9-troubleshooting)
10. [Limitations](#10-limitations)
11. [Reproducibility](#11-reproducibility)
12. [Team and Acknowledgements](#12-team-and-acknowledgements)
13. [License](#13-license)

---

## 1. Overview

| Item | Detail |
|---|---|
| Research question | Do behaviour-based clusters give lower crash losses than sector labels? |
| Stakeholder | A portfolio manager choosing holdings for diversification |
| Universe | 66 US large-cap stocks, 6 in each of the 11 GICS sectors, plus SPY as market proxy |
| Data | Daily adjusted prices from Yahoo Finance, 2 Jan 2004 to 30 Dec 2024 (5,284 trading days) |
| Test episodes | 2007-09 financial crisis, 2020 COVID crash, 2022 bear market |
| Techniques | Regression, hierarchical clustering, k-means, Monte Carlo simulation, bootstrap tests, walk-forward testing |
| Language | R (developed on 4.6.1) |

**Design principle.** Every portfolio holds 11 stocks with equal weights. Clusters are learned
on a calm training window that ends before each crash and are judged only inside the crash,
so nothing from the test period leaks into the model.

---

## 2. Summary of Results

Mean maximum drawdown of 1,000 simulated portfolios per strategy (lower is better):

| Episode | Sector | Hierarchical clusters | k-means clusters | Random |
|---|---|---|---|---|
| Financial crisis 2007-09 | 47.0% | **44.7%** | 50.3% | 47.2% |
| COVID-19 crash 2020 | 37.2% | **30.3%** | 36.0% | 37.0% |
| 2022 bear market | **19.8%** | 22.9% | 22.3% | 20.6% |

Main findings:

- Hierarchical (correlation-based) clusters beat sector portfolios in 2008 and 2020 and in 14 of
  17 walk-forward years (2008-2024), but lost in 2022.
- k-means clusters built from volatility and beta did not help (worse than sectors in 15 of 17 years).
- One stock per sector was no better than 11 random stocks in 2008 and 2020.
- Cluster portfolios held less correlated stocks than sector portfolios in all six comparisons.
- Sector labels explain crash losses far better than beta (adjusted R-squared 0.33 to 0.68, against 0.01 to 0.12).
- The 2022 loss is a composition effect: all six energy stocks (average return +63.5%) fell in one
  24-stock cluster, so cluster portfolios held an energy stock only 25% of the time.

Three crashes are three data points, so treat the conclusions as suggestive, not definitive.

---

## 3. Quick Start

```r
# 1. Open the project folder in RStudio (File > New Project > Existing Directory)
# 2. Run the scripts in order from the R console:

source("01_setup.R")                  # installs/loads packages, creates folders
source("02_download_data.R")          # downloads prices (needs internet)
source("03_clean_returns.R")
source("04_explore_plots.R")
source("05_features_regression.R")
source("06_clustering.R")
source("07_portfolio_simulation.R")
source("08_evaluation_tuning.R")
source("09_walk_forward.R")
```


---

## 4. Requirements

| Requirement | Detail |
|---|---|
| R | Version 4.6.1 |
| IDE | RStudio (recommended) |
| Internet | Needed once, for the data download |
| Disk space | About 1 GB |
| Packages | `tidyverse`, `tidyquant`, `quantmod`, `xts`, `zoo`, `corrplot`, `cluster`, `mclust`, `caTools` |

Packages are installed by `01_setup.R`. Working directory: the project root..

---

## 5. Script Reference

Scripts must be run in numeric order. `helpers.R` holds shared functions and is loaded by
scripts 05 to 09 with `source("helpers.R")`.

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `01_setup.R` | Packages, folders, stock universe, crash windows, settings | none | `data/universe.csv`, `data/events.csv` |
| `02_download_data.R` | Download adjusted prices, one CSV per ticker | Yahoo Finance | `data/raw/*.csv`, `outputs/tables/download_log.csv` |
| `03_clean_returns.R` | Quality audit, gap handling, log returns | `data/raw/*.csv` | `data/processed/*.csv`, `outputs/tables/data_quality.csv` |
| `04_explore_plots.R` | Heatmaps, rolling correlation, within vs between sector correlation | processed returns | `outputs/figures/*`, `within_between_sector_corr.csv` |
| `05_features_regression.R` | Beta, downside beta, volatility; four regression models | processed returns | `features_all_events.csv`, `regression_model_comparison.csv` |
| `06_clustering.R` | Hierarchical and k-means clustering; silhouette, ARI, stability | processed returns | `clustering_metrics.csv`, `cluster_assignments.csv`, `choose_k_silhouette.csv` |
| `07_portfolio_simulation.R` | 18,000 simulated portfolios | processed returns | `data/processed/simulations.csv`, `simulation_summary.csv` |
| `08_evaluation_tuning.R` | Bootstrap and Wilcoxon tests, tuning grid, held-out 2022 test | `simulations.csv` | `stats_comparisons.csv`, `tuning_results.csv`, `heldout_2022_results.csv` |
| `09_walk_forward.R` | Yearly walk-forward test, 2008-2024 | processed returns | `walk_forward_results.csv`, `walk_forward_verdict.csv` |
| `helpers.R` | Shared functions (windows, features, clustering, portfolio metrics) | none | none |

Approximate run times on a modern laptop: download 5-10 minutes, simulation 1-2 minutes,
tuning a few minutes, walk-forward 1-2 minutes. Other scripts take seconds.

---

## 6. Repository Structure

```
.
|-- 01_setup.R
|-- 02_download_data.R
|-- 03_clean_returns.R
|-- 04_explore_plots.R
|-- 05_features_regression.R
|-- 06_clustering.R
|-- 07_portfolio_simulation.R
|-- 08_evaluation_tuning.R
|-- 09_walk_forward.R
|-- helpers.R
|-- README.md
|-- data/
|   |-- raw/          one CSV per ticker (created by 02)
|   `-- processed/    clean prices, returns, simulations
`-- outputs/
    |-- figures/      PNG plots
    `-- tables/       result CSVs
```

`data/` and `outputs/` are created by the scripts. 

---

## 7. Method

**Data and preparation.** Adjusted closing prices (corrected for splits and dividends) are
converted to daily log returns. The audit found no missing, duplicate or non-positive prices.
Extreme daily moves are kept because crash days are the object of study.

**Train and test windows.**

| Episode | Training window | Test (crash) window |
|---|---|---|
| Financial crisis | 2004-01-01 to 2007-09-30 | 2007-10-09 to 2009-03-09 |
| COVID-19 | 2015-01-01 to 2019-12-31 | 2020-02-19 to 2020-04-30 |
| 2022 bear market | 2017-01-01 to 2021-12-31 | 2022-01-03 to 2022-10-14 |

**Features (training window only).** Annualised volatility, annualised mean return, beta
(`lm(stock ~ SPY)`), downside beta (beta on market-down days), average correlation with peers.

**Regression.** Four `lm()` models of crash return: beta only; beta, downside beta,
volatility and average correlation; sector only; sector plus beta.

**Clustering (k = 11, matching the number of sectors).**
- Hierarchical: `hclust`, average linkage, distance = `sqrt(2 * (1 - correlation))`
- k-means: `kmeans`, 50 starts, on the five scaled features
- Evaluation: silhouette width, adjusted Rand index against sectors, stability under
  80% resampling, and fit to crash-window correlations

**Portfolio experiment.** Sector portfolio (one random stock per sector), cluster portfolio
(one random stock per cluster) and random portfolio (11 random stocks). Each strategy is
simulated 1,000 times per episode and clustering method. Metrics: maximum drawdown,
volatility, average correlation of holdings, total return.

**Statistics.** 95% bootstrap intervals (2,000 resamples), Wilcoxon rank-sum tests and the
probability that a random portfolio from one strategy beats one from another. With 1,000
simulated portfolios p-values are tiny for any difference, so effect sizes and intervals
are the main evidence.

**Tuning.** 80 settings (k, training lookback, linkage rule, feature set), selected on the
2008 and 2020 episodes only. The 2022 episode is held out for the final test.

**Walk-forward test.** For each year from 2008 to 2024: cluster on the previous three years,
build 300 portfolios per strategy, measure maximum drawdown in the next calendar year.

---

## 8. Outputs

| Location | Contents |
|---|---|
| `outputs/figures/` | Correlation heatmaps (calm and crash, per episode), dendrograms, cluster-versus-sector tables, drawdown distributions and curves, forest plot, tuning heatmap, walk-forward charts |
| `outputs/tables/` | `data_quality.csv`, `download_log.csv`, `features_all_events.csv`, `regression_model_comparison.csv`, `clustering_metrics.csv`, `cluster_assignments.csv`, `simulation_summary.csv`, `stats_comparisons.csv`, `tuning_results.csv`, `heldout_2022_results.csv`, `walk_forward_results.csv`, `walk_forward_verdict.csv` |
| `data/processed/` | Cleaned prices, returns, and the simulated portfolio table |

---



## 09. Limitations

- Survivorship bias: the universe is today's large caps, so failed or acquired companies are missing.
- Small sample: 66 stocks, three crashes, and 17 overlapping yearly tests.
- Simplified portfolios: equal weights, daily rebalancing, no transaction costs.
- Current GICS sector labels are applied to the whole history.
- Bootstrap intervals measure the randomness of stock picking, not uncertainty about the market.
- "One stock per cluster" is a simple rule, not an optimised strategy, and results partly reflect uneven cluster sizes.

---


## 12. Team and Acknowledgements

**Group [number]**

| Name | Student ID | Contribution |
|---|---|---|
| [Name] | [ID] | [e.g. data preparation and EDA] |
| [Name] | [ID] | [e.g. clustering and evaluation] |
| [Name] | [ID] | [e.g. report and visualisation] |
