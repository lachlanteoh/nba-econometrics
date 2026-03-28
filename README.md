# NBA Tanking & Revenue Analysis

Empirical panel data study answering two questions:
1. Does deliberate tanking improve NBA franchise economics in the long run?
2. Should mediocre teams (7th–10th seed) trade their veterans and tank rather than staying stuck in the "valley of mediocrity"?

## Key findings

**Tanking vs never-tanking:**
- Callaway–Sant'Anna staggered DiD finds a **+10–12% attendance recovery** from t+3 onwards, with CIs excluding zero
- TWFE tank coefficient on revenue: **−0.1%** (not significant) — short-term cash flow damage is smaller than conventional wisdom suggests
- Franchise value appreciates **faster for tanking teams** from t+2 onwards vs non-tanking franchises
- Pre-period TWFE coefficients are statistically indistinct from zero, supporting parallel trends

**Tank vs Mediocrity vs Contention (three-regime analysis):**
- Raw NPV: Tanking = **$283M** | Mediocre = **$359M** | Contending = **$463M**
- The NPV gap between tanking and mediocrity ($76M) is **not statistically significant** (Welch t-test, p>0.05)
- TWFE finds no significant revenue or franchise value difference between tanking and mediocrity
- However, **franchise value trajectories favour tanking from t+2** — mediocrity sacrifices long-run asset appreciation without a compensating revenue premium
- Tanking is a **high-variance strategy**: NPV ranges from near zero to $1.5B+ (OKC, Philadelphia) vs a tight $200–400M cluster for mediocre teams
- Contending dominates on all metrics — the real question is whether a mediocre team can reach contention without going through a tank

## Data sources

| Source | Variables | Seasons |
|--------|-----------|---------|
| Kaggle / wyattowalsh (`nba.sqlite`) | Win/loss, attendance, draft picks | 2000–2022 |
| Forbes NBA Financials (Rodney Fort) | Revenue, operating income | 2001–2023 |
| Forbes NBA Valuations | Franchise value | 2001–2023 |
| Team Marketing Report (Rodney Fort) | Avg ticket price, fan cost index | 2001–2022 |

**Panel:** 30 franchises × 22 seasons (2000–2023) — ~654 team-season observations, 5 outcome variables.

## Scripts

Run in order:

```
00_setup.R           Install packages, set global paths
01_extract.R         Query SQLite → outputs/nba_panel_raw.csv
02_clean.R           Clean, merge Forbes data, build tanking indicator
                     → outputs/nba_panel_clean.csv
03_analysis.R        TWFE × 5 outcomes, event study, CS-DiD, heterogeneity, NPV
                     → outputs/twfe_results.txt, event_study_coefs.csv,
                       cs_att.csv, heterogeneity.csv, npv_summary.csv
04_plots.R           Main results figures (Panels A–F)
                     → outputs/nba_tanking_results.png
05_fan_elasticity.R  Shiny app — fan elasticity by franchise
06_extra_plots.R     Supporting figures (Panels G–J)
                     → outputs/nba_tanking_extra.png
07_team_explorer.R   Shiny app — per-franchise deep dive
08_regimes.R         Three-regime analysis + hypothesis tests
                     → outputs/nba_regime_comparison_full.png
                       outputs/hypothesis_tests_regimes.txt
```

## Setup

1. Download `nba.sqlite` from [Kaggle — wyattowalsh/basketball](https://www.kaggle.com/datasets/wyattowalsh/basketball)
2. Download Forbes financial data from [Rodney Fort's Sports Business Data](https://rodneyforts.com/data-resources/) and save as `forbes_master.csv` in the project root
3. Update `DB_PATH` in `00_setup.R` to point to your `nba.sqlite` file
4. Open RStudio and set the working directory to this folder
5. Run `source("00_setup.R")` — installs all packages
6. Run scripts 01–08 in order

## Packages

| Package | Purpose |
|---------|---------|
| `DBI` + `RSQLite` | SQLite database connection |
| `tidyverse` | Data wrangling + ggplot2 |
| `fixest` | Two-way fixed effects regression (TWFE) |
| `did` | Callaway–Sant'Anna staggered DiD |
| `broom` | Tidy model output |
| `patchwork` | Combine ggplot2 panels |
| `scales` | Axis formatting |
| `shiny` | Interactive Shiny apps |
| `plotly` | Interactive charts in Shiny |
| `DT` | Interactive tables in Shiny |
| `ggrepel` | Non-overlapping labels (06_extra_plots.R) |

## Tanking indicator

A team-season is classified as a tank if either:

**(a) Sustained tank** — `win_pct < 0.35` for ≥ 2 consecutive seasons

**(b) Single-season intentional tank** — `win_pct < 0.35` AND prior season win% > 0.45 AND win% drop > 0.15 in one year (captures teams deliberately dismantling for a hyped draft class)

Teams can have **multiple distinct tank episodes** (e.g. Philadelphia 76ers tanked in ~2005 and again in 2014). Each episode gets its own `episode_id` and `event_time`, allowing the CS-DiD to treat them as separate treatment cohorts.

## Three-regime definitions (08_regimes.R)

| Regime | Definition |
|--------|-----------|
| Tanking | `tank == 1` per composite indicator above |
| Mediocre | Made playoffs but as 7th–10th seed (`season_rank` 9–16) |
| Contending | Top-6 seed (`season_rank` ≤ 8) |

Only sustained spells of ≥ 2 consecutive seasons in a regime are included, to avoid classifying one-off good/bad years as strategic choices.

## Hypothesis tests (08_regimes.R)

| Test | Method | Question |
|------|--------|----------|
| H1 | Welch t-test | NPV(Tanking) = NPV(Mediocre)? |
| H2 | Welch t-test | NPV(Contending) = NPV(Mediocre)? |
| H3 | Pairwise t-tests | All three regime pairs |
| H4 | One-way ANOVA + Tukey HSD | Does regime explain NPV variation? |
| H5 | TWFE | Revenue: Mediocre vs Tanking (base) |
| H6 | TWFE | Franchise value: Mediocre vs Tanking |
| H7 | TWFE | Attendance: Mediocre vs Tanking |

## NPV methodology

For each regime spell we compute:

```
NPV = PV(annual revenue vs league average) + PV(franchise value change)
```

- Revenue excess/deficit discounted at **8%** per season over the spell
- Franchise value change discounted at 8% to start of spell
- Only spells of ≥ 3 seasons included for stability
- League-average revenue used as the opportunity cost benchmark

## Limitations

- **Short panel** — 30 teams × 22 seasons limits statistical power, particularly for franchise value regressions where CIs are wide
- **No payroll data** — payroll contraction is a strong signal of intentional tanking but is absent from the SQLite database; Spotrac data would strengthen the tanking indicator
- **Forbes valuations** are estimates, not audited financials — measurement error in the dependent variable attenuates regression coefficients toward zero
- **Regime classification** is based on seeding, which conflates market size effects with strategic choice
- **Tanking is endogenous** — teams don't tank randomly; selection into tanking may bias ATT estimates despite DiD design

## Repository

[github.com/lachlanteoh/nba-econometrics](https://github.com/lachlanteoh/nba-econometrics)
