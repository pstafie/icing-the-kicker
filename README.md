# Does Icing the Kicker Work? — BIOSTAT 681 Final Project

Philip Stafie (STAFIE)

Estimates the average treatment effect on the treated (ATT) of icing the kicker
(a defensive timeout immediately before an NFL field-goal attempt) on the
probability the kick is made, using propensity scores and a doubly robust
estimator. This code reproduces every number, table and figure in the final report.

## 1. Software

- **R ≥ 4.3** (tested with R 4.3–4.5) with packages:
  `data.table`, `MatchIt`, `sandwich`, `lmtest`, `ggplot2`, and optionally `nflreadr`.
  `splines` ships with R.
  ```r
  install.packages(c("data.table", "MatchIt", "sandwich", "lmtest", "ggplot2", "nflreadr"))
  ```
- **Python 3 with matplotlib**: only for the DAG figure (Figure 1), which is a drawing,
  not a computed result. The finished figure is already in `output/fig_dag.png`.

## 2. Data access

Public NFL play-by-play data from the nflverse project, seasons 2010–2025
(<https://github.com/nflverse/nflverse-data/releases/tag/pbp>). Free; no account or
registration needed. `R/01_build_data.R` downloads it automatically:

- if `nflreadr` is installed, it calls `nflreadr::load_pbp(2010:2025)`;
- otherwise it downloads the official `play_by_play_<year>.rds` files into `data/raw/`
  (about 600 MB; one-time).

An internet connection is needed the first time. Raw data are not included in this repository.

## 3. How to run

Set the working directory to this folder (the one containing `R/` and this README), then:

**RStudio** (Session → Set Working Directory → Choose Directory):
```r
source("R/01_build_data.R")   # builds data/fg_analysis.rds         (~1–2 min)
source("R/02_analysis.R")     # all estimates, tables and figures   (~5 min)
```

**Command line** (macOS/Linux terminal or Windows PowerShell):
```
Rscript R/01_build_data.R
Rscript R/02_analysis.R
python3 R/dag_figure.py       # optional: redraws Figure 1
```

Random seeds are fixed (681, 682, 683), so reruns give identical results. The number
of bootstrap replicates can be changed with environment variables `B_MAIN`
(default 500) and `B_SENS` (default 300).

## 4. Files

| File | What it does |
|---|---|
| `R/00_functions.R` | Confounder set X; propensity score; ATT estimators (odds weighting, outcome regression, doubly robust); kicker-cluster bootstrap; standardized mean differences; E-value |
| `R/01_build_data.R` | Downloads the data; links each field goal to timeouts before it; builds treatment, outcome, covariates and the analytic samples |
| `R/02_analysis.R` | Overlap, 1:3 and 1:1 propensity-score matching (MatchIt), balance, ATT estimates, results by distance, sensitivity analyses, E-value, figures |
| `R/dag_figure.py` | Draws the DAG (Figure 1) |

## 5. Where each report result comes from

| Report item | Output file (in `output/`) | Script |
|---|---|---|
| Table 1, sample steps | `sample_flow.csv` | 02 |
| Table 1, characteristics | `descriptives.csv` | 02 |
| Table 2, all ATT estimates and 95% CIs | `att_results.csv` (columns `att_pts`, `lo_pts`, `hi_pts`) | 02 |
| E-value (Section 4) | `evalue.csv` | 02 |
| Overlap, effective sample size, largest weight, max SMD, kickers with >20 kicks | `analysis_log.txt` | 02 |
| Missing-data counts (Appendix A) | printed by 01 | 01 |
| Figure 1, DAG | `fig_dag.png` | `dag_figure.py` |
| Figure 2, propensity-score overlap | `fig_overlap.png` | 02 |
| Figure 3, covariate balance (Love plot) | `fig_love.png`, `balance_smd.csv` | 02 |
| Figure 4, ATT by method | `fig_att.png` | 02 |
| Figure 5, ATT by distance | `fig_by_distance.png` | 02 |

## 6. Key definitions (`R/01_build_data.R`)

- **Treatment (A), iced:** a defensive timeout between the previous play and the field-goal attempt.
- **Outcome (Y), made:** `field_goal_result == "made"`; missed and blocked = 0.
- **Timeouts before the kick:** recorded defensive timeouts remaining + 1 if iced (the recorded value is after the icing timeout, so it is post-treatment).
- **Main sample:** the defense had ≥ 1 timeout before the kick, and a timeout had no clock value: the clock was already stopped (incomplete pass or spike, late-half out of bounds, penalty, offensive timeout or two-minute warning), the defense was leading, or ≤ 5 seconds remained in the half. 12,136 kicks, 694 iced.
- **Kicker skill:** distance-adjusted makes above expectation on the kicker's earlier attempts only, divided by (earlier attempts + 20), which shrinks kickers with few attempts toward the league average.
- **Missing data:** temperature and wind are not recorded indoors (set to 70°F and 0 with an indoor indicator); outdoor kicks missing weather get a separate indicator; missing surface is coded as not grass. No kicks are dropped.
