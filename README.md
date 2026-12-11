# Who Falls Behind, and Why: a Justice Gap Metric for International Climate Finance, 2010–2023

MSc Business Analytics dissertation, University of Bath, 2026 — awarded **Distinction**.
Author: **Ela Zribi** · [Portfolio](https://elazribi.netlify.app)

## The question

Rich countries have promised developing countries climate finance on the basis of need. Does the money actually go where need says it should?

This project builds a **Justice Gap Metric**: for every recipient country and year, it compares the climate finance a country **actually received** with what a model of **need alone** predicts it should have received.

```
Justice Gap = need-predicted finance − actual finance      (positive = under-funded)
```

## Headline findings

- **Need explains only about a fifth of how climate finance is allocated.** The best need-only model reaches an out-of-fold R² of 0.22 on total climate finance.
- **Vulnerability barely drives allocation.** In the need model, vulnerability accounts for 4.7% of SHAP attribution for total flows (7.3% for adaptation), against 48.5% for population. In the panel regressions, vulnerability is not significant in any specification.
- **The gap is concentrated in a small group.** A k-means typology of 135 countries finds four types. Twelve resource-rich and sanctioned states (e.g. Iran, Venezuela, Syria) carry most of the measured under-funding, with 92% of them under-funded — a sign of non-participation in the concessional finance system rather than donor neglect.
- **The most vulnerable, least ready countries (the "low funding trap", 51 countries) sit near parity** — not because they are fairly funded, but because a need model built mostly on population predicts roughly what they already get. The counterfactual is only as demanding as its features.
- **To 2035, the redistribution needed grows** from about $7.5bn in 2024 to $13–17.5bn in 2035, depending on whether finance grows at the COP29 pledge rate (7.6%/yr) or the observed trend (5.0%/yr).

![Four country types](figs/fig_4_3_clusters.png)

![The Justice Gap under two post-COP29 scenarios](figs/fig_band.png)

## Data

A country-year panel of **135 developing countries, 2010–2023 (1,861 country-years)**, merged from four public sources:

| Source | Used for |
| --- | --- |
| OECD Creditor Reporting System (CRS) | Climate finance received: bilateral ODA commitments tagged with Rio Markers (adaptation, mitigation, total), constant 2024 USD |
| ND-GAIN Country Index | Climate vulnerability and readiness |
| World Bank Worldwide Governance Indicators | Governance (mean of the six estimates) |
| World Bank World Development Indicators | GDP per capita, population, income group |

The raw files are about 3.7 GB, too large for GitHub. See [`data/README.md`](data/README.md) for where to download them and where to put them.

## Method

**Phase 1 — Panel econometrics (R: `fixest`, `plm`).** Two-way fixed-effects regressions of climate finance on vulnerability, readiness, governance, income group and their interactions, with country-clustered standard errors. A Hausman test (classical and cluster-robust) rejects random effects. Four robustness checks: alternative Rio Marker coding, one-year lags, winsorised outcomes, and the Hausman test. The only result robust across all four is the positive effect of governance on mitigation finance.

**Phase 2 — Need-only counterfactual (R: `ranger`, `xgboost`).** Linear regression, Random Forest and XGBoost trained on four need features only (vulnerability, readiness, population, GDP per capita), with governance and income deliberately excluded. Grouped 5-fold cross-validation keeps each country in a single fold; hyperparameters are tuned by nested CV. A three-model average beats every single model on all six outcomes. Predictions become need-based shares of each year's actual total, so the gap measures *distribution*, not adequacy.

**Explainability.** Exact Shapley values, computed by brute force over all feature subsets for each model and verified to add up to the predictions exactly.

**Phase 2b — Country typology (R: `cluster`, `factoextra`).** K-means (k = 4) on vulnerability, readiness and log climate finance per capita; stable across random seeds. The Justice Gap is used to describe the clusters, not to form them.

**Phase 3 — Projection to 2035.** Population is projected by country trend, other need features held at their last values, and the final model's need shares are applied under two finance-growth scenarios. Annual figures 2024–2035, with 2030 reported as a better-supported waypoint.

![Robustness of the key panel coefficients](figs/fig_4_1.png)

## Repository structure

```
justice-gap-metric/
├── src/00_setup.R        # the full pipeline, in sections: data → Phase 1 → Phase 2 → typology → Phase 3
├── figs/                 # figures used in the dissertation
├── outputs/tables/       # exported tables
├── appendix_A1–A4.csv    # appendix results tables
├── data/README.md        # how to download the raw data (data itself not included)
├── renv.lock             # exact package versions (R 4.5.1)
└── justice-gap.Rproj     # RStudio project
```

## Reproducing the results

1. Clone the repo and open `justice-gap.Rproj` in RStudio.
2. Run `renv::restore()` to install the exact package versions in `renv.lock`.
3. Download the raw data into `data/raw/` as described in [`data/README.md`](data/README.md).
4. Run `src/00_setup.R` section by section, top to bottom.

The script is kept exactly as it was used for the dissertation. Blocks marked `SUPERSEDED — DO NOT RUN` or `DO NOT RE-RUN` are earlier versions or one-time steps, kept as an audit trail of how the method evolved; skip them.

## Tools

R 4.5.1 · renv · tidyverse · data.table · fixest · plm · ranger · xgboost · cluster · factoextra · ggplot2
