# Nimbus Logistics – Early Attrition Dashboard (Group VII)

R Shiny dashboard for the People Analytics group project: data cleaning, exploratory analysis,
sourcing cost, exit diagnosis, two machine-learning models, cost-based thresholds, ROI and a live risk scorer.

## How to run
1. Unzip the folder. Keep the structure: `app.R`, `R/`, `data/`.
2. Open `app.R` in RStudio.
3. First time only, in the console: `source("install_packages.R")`
4. Click **Run App** (or `shiny::runApp()`).

Start-up takes about about 10 seconds because the data is cleaned and both logistic regression models are trained on launch.
To use updated data from the faculty, replace the CSVs in `data/` with files of the same names and restart.

## Files
| File | What it does |
|---|---|
| `R/clean.R` | Cleans all four tables and logs every change (duplicates, label variants, Excel shift dates, wages as text, impossible values, missing values), then engineers features |
| `R/model.R` | Leakage guard, train-only imputation, logistic regression (one model at offer stage, one at day 7), metrics and cost curve |
| `app.R` | The dashboard (10 tabs) |
| `data/` | The five CSVs provided |

## Modelling design
- **Target:** `left_within_45d` (1 = left within 45 days).
- **Time split:** train on hires who joined Apr 2024 – Mar 2025, test on Apr 2025 – Mar 2026.
- **Model A – pre-hire:** only information available at offer stage.
- **Model B – day-7 early warning:** adds day-1/week-1 onboarding checkpoints, week-1 delays and the day-7 pulse
  (including non-response). Trained only on hires still employed on day 7.
- **Excluded:** outcome columns (exit day/type/reason, settlement, days worked, 90-day flag, exit cost),
  day-14 columns (training %, overtime), and gender/age (fairness – used only in the audit tab).

## Tabs
1. Overview 2. Data cleaning 3. Explore drivers 4. Sourcing & cost 5. Why people leave
6. ML models 7. Threshold & ROI 8. Risk scorer 9. Week-1 watchlist 10. Fairness check
