# Beyond the Crime Scene: Key Drivers of Intentional Homicide

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Method](https://img.shields.io/badge/method-robust%20negative%20binomial-7a0c0c)
![Sample](https://img.shields.io/badge/sample-107%20countries%20(2021)-555)

A cross-country statistical study of **what drives intentional homicide** in 107 countries (2021). It combines missing-data imputation, multivariate outlier detection, Lasso variable selection and a **robust negative binomial regression** (M-estimation) so that a few extreme countries do not distort the results.

> **Graduation project**, Statistics Department, Faculty of Economics and Political Science, Cairo University (2024/2025), supervised by Dr. Marwah Sabry Siam.
> **Team:** Alaa Mohammed Metwally, Enas Tamer Hamdy, Kholoud Khaled Elaraby, Loubna Saad Ahmed, Sondos Yehia Ahmed.
> **My contribution:** [write 1–2 lines: e.g. imputation, outlier detection, model fitting in R]

📄 **Full report (PDF):** [Google Drive](https://drive.google.com/file/d/1uQoTuSWt61VcrpG57D5HyhS4adTeuX8m/view?usp=drive_link)

---

## Key results

| Driver | Effect on expected homicide **rate** (holding others fixed) | Significant? |
|---|---|---|
| Crime index | **+6.4%** per index point | ✅ p < 0.001 |
| Unemployment² | **+0.17%** per squared unit (effect grows at higher unemployment) | ✅ p < 0.001 |
| Corruption score (higher = cleaner) | **−1.3%** per CPI point | ✅ p = 0.017 |
| Temperature | +0.9% | ❌ p = 0.46 |
| Food insecurity² | ≈ 0 | ❌ p = 0.75 |

- Final model: robust NB, Tukey tuning `c.tukey.beta = 4`, `c.tukey.sigma = 3`, offset `log(population)`.
- Fit: robust weighted correlation R² = **0.82**; overdispersion coefficient = **0.53** (reduced, but still present).
- Takeaway: lower unemployment and corruption are associated with lower homicide rates; the crime index is by far the strongest signal.

![Significance of the final model's drivers](assets/final_model_significance.png)

---

## The data

One row per country, 2021 (cross-section). Response = number of intentional-homicide victims.

| Group | Variables | Source |
|---|---|---|
| Response | Intentional homicide victims (count) | World Bank (from UNODC) |
| Economic | Unemployment, GDP growth, health expenditure, food insecurity | World Bank |
| Environmental | Temperature | World Bank |
| Social | Population, internet usage rate | World Bank, Arab Development Portal |
|  | Rural population share | Our World in Data |
|  | Human Development Index (HDI) | UNDP |
| Governance | Corruption Perceptions Index | Transparency International |
|  | Crime index (perception-based) | Numbeo 2021 |

Homicides are highly right-skewed: Brazil, India, Mexico, South Africa and the USA dominate the counts.

<p align="center">
  <img src="assets/world_map.png" width="48%" alt="World map of homicide victims">
  <img src="assets/top5_countries.png" width="48%" alt="Top 5 countries by victims">
</p>

---

## Method

```mermaid
flowchart LR
    A[Merge sources<br/>107 countries] --> B[Missing data<br/>MAR → MICE-CART]
    B --> C[Outliers<br/>Isolation Forest]
    C --> D[EDA<br/>scatter · log · multivariate]
    D --> E[Lasso<br/>variable selection]
    E --> F[Poisson<br/>overdispersed ✗]
    F --> G[Negative binomial<br/>outlier-sensitive ✗]
    G --> H[Robust NB<br/>Tukey M-estimation ✓]
    H --> I[Transformations<br/>+ final model]
```

### 1. Data preparation
- **Missing values** (0.9%–13.1% per variable) were confirmed **MAR** and imputed with **MICE using CART**. Densities before/after imputation were compared to check the distributions were preserved.
- **Outliers:** Isolation Forest (200 trees, anomaly-score threshold 0.65) flagged one country, **Afghanistan** (score 0.697: low HDI, high food insecurity, negative GDP growth). It was not dropped; the robust model down-weights its influence instead.
- **Variable selection:** Lasso (CV, λ min) kept crime index, corruption score, unemployment, food insecurity and temperature, and shrank health expenditure, internet rate, GDP growth, HDI and rural share to zero. With only 107 observations, keeping the model small matters for a robust estimator.

![Data preparation](assets/data_prep.png)

### 2. Why a robust negative binomial?
| Model | Problem |
|---|---|
| Poisson | Strong overdispersion in the counts |
| Negative binomial | Sensitive to extreme countries (Brazil, India, ...) |
| **Robust NB** (`nb.glm.rob`) | Down-weights outliers (weights 0 to 1) without deleting them; `log(population)` offset models the **rate** per capita |

Because M-estimation has no usual likelihood, AIC/BIC are not available, so fit was judged with residual/fitted plots and a **robust weighted correlation R²** (a correlation-based measure, so it can miss patterns such as overdispersion).

### 3. Model selection
The tuning constants (`c.beta`, `c.sigma`) were compared on fit, overdispersion and how many countries get zero weight. Then squared transformations of unemployment, food insecurity and corruption were tested. The final model keeps the **Unemployment² + Food insecurity²** version, which has the most significant predictors even though other variants have a higher R².

![Model selection](assets/model_selection.png)

---

## Final model fit

![Fitted vs observed](assets/fitted_vs_observed.png)

Most countries sit near the equality line. Exceptions worth investigating: **South Africa** is over-predicted, while **Mexico** and **Myanmar** received zero weight (treated as special cases outside the model's scope).

---

## Limitations
- **Small sample** (n = 107) limits how many predictors the robust model can support.
- **Cross-sectional, observational:** results are associations, not causal effects.
- Missing drivers: weapons ownership, drugs, alcohol and mental-health data were not available for all countries.
- The crime index is **perception-based** (Numbeo), not a measured crime rate.
- Overdispersion remains (0.53), and the weighted R² is not likelihood-based.
- Zero-weight countries (e.g. Mexico, Myanmar) are excluded from inference.

---

## Repository structure

| File | What it does |
|---|---|
| `missing_data_imputation.R` | MCAR test, MICE-CART imputation, pooled models, overdispersion checks |
| `graph Before and After Imputation.R` | Density plots before vs after imputation |
| `outliers_detection_isolation_forest.R` | Isolation Forest, validation and sensitivity plots |
| `eda_bivariate_analysis.R` | Correlations, scatter/density/bubble plots (`GGally`, `ggplot2`) |
| `robust_nb_model_setup.R` | Robust NB setup, Wald / saddlepoint hypothesis tests, joint tests, weighted residual plots |
| `robust_nb_fits_nonscaled.R` | Robust NB fits (scaled / non-scaled), deviance, pseudo-R² |
| `model_fits_and_plots.R` | Tuning comparison (`c.beta`/`c.sigma`) and fitted/residual plots |
| `goodness_of_fit_diags.R` | Pearson/deviance χ², pseudo-R², robust model diagnostics |
| `assets/` | Figures used in this README |

Suggested order: imputation → outliers → EDA → model setup → fits → diagnostics.

## How to run

**Requirements:** R [version], and these packages: `robNB`, `mice`, `isotree`, `missForest`, `GGally`, `ggplot2`, `ggrepel`, `dplyr`, `readr`, `purrr`, `psych`, `moments`, `wbacon`, `sandwich`, `lmtest`, `pscl`, `MASS`, `AER`, `BaylorEdPsych`.

```r
install.packages(c("mice","isotree","missForest","GGally","ggplot2","ggrepel","dplyr",
                   "readr","purrr","psych","moments","sandwich","lmtest","pscl","MASS","AER"))
# robNB, wbacon, BaylorEdPsych: [add install source/command you used]
```

**Data:** the scripts read local CSV files that are **not included in this repository** (data come from the public sources listed above). Expected files: `finaldata.csv`, `finaldata_after_imp.csv`, `Data Before Any Imputation.csv`, `phase1_missing2.csv`. [Add a `data/` folder or a link, then set the working directory to it.]

## Acknowledgements
Supervisor: Dr. Marwah Sabry Siam. Data: UNODC, World Bank, Transparency International, Numbeo, UNDP, Our World in Data, Arab Development Portal.
