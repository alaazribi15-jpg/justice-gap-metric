# Who Falls Behind, and Why: a Justice Gap Metric for International Climate Finance, 2010–2023

MSc Business Analytics dissertation, University of Bath, 2026 — awarded **Distinction**.
Author: **Ela Zribi** · [Portfolio](https://elazribi.netlify.app) · 📄 [**Read the full dissertation (PDF)**](Zribi_2026_Justice_Gap_Dissertation.pdf)

## The question

Rich countries have promised developing countries climate finance on the basis of need. Does the money actually go where need says it should?

This project builds a **Justice Gap Metric**: for every recipient country and year, it compares the climate finance a country **actually received** with what a model of **need alone** predicts it should have received.

```
Justice Gap = need-predicted finance − actual finance      (positive = under-funded)
```

## Headline findings

- **Vulnerability is not detectably related to allocation — by two independent methods.** In two-way fixed-effects panels, no vulnerability coefficient is distinguishable from zero (on wide intervals). In a need-only machine-learning model free to fit any non-linearity, vulnerability gets 4.7% of SHAP attribution for total flows (7.3% for adaptation), against 48.5% for population. Governance, by contrast, predicts allocation, robustly on mitigation.
- **Need explains only about a fifth of allocation.** The need-based counterfactual explains 22% of the variation in climate finance (out-of-fold R² 0.22); the Justice Gap carries the rest.
- **The gap is concentrated, not diffuse.** The 6% of country-years with no climate finance at all account for the whole net positive gap. The most under-funded countries are not under-served inside the concessional system — they sit outside it.
- **Four country types, one outlier group.** K-means on 135 countries gives four typologies (weak structure: silhouette ≤ 0.330, reported as such). One cluster of twelve — sanctioned or conflict-affected states (e.g. Iran, Syria, Venezuela) and upper-middle-income economies financed on other terms (e.g. China, Malaysia, Kazakhstan) — carries a mean gap more than forty times the next highest, with 92% of its members under-funded.
- **About three in every ten dollars would need to move between countries** to reach a need-based distribution: 28.4% in 2024 and 29.8% in 2035, identical under both post-COP29 scenarios — a bigger goal changes the size of the pot, not its distribution. In dollars, that is $7.3–7.5bn in 2024, rising to $13.0–17.5bn by 2035.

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

**Phase 1 — Panel econometrics (R: `fixest`, `plm`).** Two-way fixed-effects regressions of climate finance on vulnerability, readiness, governance, income group and their interactions, with country-clustered standard errors. A Hausman test (classical and cluster-robust) rejects random effects. Three further robustness checks: alternative Rio Marker coding, one-year lags and winsorised outcomes. Which coefficients reach significance depends on the marker coding and the timing convention — itself a reported finding.

**Phase 2 — Need-only counterfactual (R: `ranger`, `xgboost`).** Linear regression, Random Forest and XGBoost trained on four need features only (vulnerability, readiness, population, GDP per capita), with governance and income deliberately excluded on normative grounds. Nested grouped 5-fold cross-validation keeps each country in a single fold. A three-model average is best or tied-best on all six outcomes. Predictions become need-based shares of each year's actual total, so the gap measures *distribution*, not adequacy. Country-level uncertainty comes from a 200-replicate cluster bootstrap that refits all three learners.

**Explainability.** Exact Shapley values, computed by brute force over all 16 feature coalitions and verified against the closed-form linear solution (to 2.2e-15) and for whole-panel additivity (to 2.6e-13).

**Phase 2b — Country typology (R: `cluster`, `factoextra`).** K-means (k = 4) on vulnerability, readiness and log climate finance per capita; the same partition across random seeds. The Justice Gap describes the clusters but does not form them.

**Phase 3 — Projection to 2035.** Population is projected by country trend, other need features held at their last values, and the final model's need shares are applied under two finance-growth scenarios (COP29 pledge rate, 7.6%/yr; observed trend, 5.0%/yr), with 2030 reported as a better-supported waypoint.

![Robustness of the key panel coefficients](figs/fig_4_1.png)

## Repository structure

```
justice-gap-metric/
├── Zribi_2026_Justice_Gap_Dissertation.pdf   # the submitted dissertation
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

Every stochastic step is seeded, so results reproduce exactly. The script is kept as it was used for the dissertation: blocks marked `SUPERSEDED — DO NOT RUN` or `DO NOT RE-RUN` are earlier versions or one-time steps, kept as an audit trail of how the method evolved; skip them.

## Tools

R 4.5.1 · renv · tidyverse · data.table · fixest · plm · ranger · xgboost · cluster · factoextra · ggplot2
