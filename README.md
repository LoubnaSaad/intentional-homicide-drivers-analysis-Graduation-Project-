![Beyond the Crime Scene banner with key figures](assets/banner.svg)

[![Read the report](assets/btn-report.svg)](https://drive.google.com/file/d/1uQoTuSWt61VcrpG57D5HyhS4adTeuX8m/view?usp=drive_link) [![Results](assets/btn-results.svg)](#results) [![Method](assets/btn-method.svg)](#method) [![Run it](assets/btn-run.svg)](#run-it)

**What drives homicide rates across countries, when a handful of extreme countries would otherwise distort the answer?**
Higher crime levels and unemployment go with higher homicide rates, cleaner governance goes with lower rates, and a robust negative binomial model keeps Brazil, India and Mexico from steering the result.

**Skills:** statistical modelling in R, robust regression, missing-data imputation, outlier detection, variable selection

---

## Results

![Effect sizes and significance of the three main drivers of homicide rates](assets/results.svg)

Robust negative binomial model with a `log(population)` offset (Tukey tuning `c.beta = 4`, `c.sigma = 3`). Robust weighted R² **0.82**, overdispersion **0.53**. Temperature and food insecurity² are not significant. Results are associations, not causal effects.

## What makes this project different

- **A recent robust method:** the model uses a robust negative binomial estimator (M-estimation) that was not yet available in standard R packages.
- **Our own goodness-of-fit measures:** M-estimation has no usual likelihood, so AIC and BIC cannot be used. The team built its own fit measures, such as the robust weighted R², to judge and compare the models.

## Data

107 countries, 2021, one row per country.

![Bar chart of the five countries with the most homicides in 2021](assets/data.png)

<details>
<summary><b>Variables and sources</b> (click to expand)</summary>

| Variable | Meaning | Source |
|---|---|---|
| Homicide victims | Response (count) | World Bank / UNODC |
| Population | Offset (`log`) | World Bank |
| Crime index | Perceived crime level | Numbeo 2021 |
| Corruption score | Corruption Perceptions Index (higher = cleaner) | Transparency International |
| Unemployment, GDP growth, health expenditure, food insecurity, temperature | Economic and environmental indicators | World Bank |
| Internet rate | Internet usage | World Bank, Arab Development Portal |
| Rural population | Rural share | Our World in Data |
| HDI | Human Development Index | UNDP |

</details>

## Method

![Data preparation steps: missing values, outlier detection and variable selection](assets/method.png)

Poisson regression is overdispersed and the plain negative binomial is pulled by extreme countries. The robust version (`nb.glm.rob`) down-weights them instead of deleting them.

![Comparison of tuning settings and transformations for the robust model](assets/model_choice.png)

## Fit

![Fitted versus observed homicide counts by country](assets/fit.png)

## Limitations and next steps

- 107 observations limit how many predictors the model can support
- Cross-sectional data, and the crime index is perception-based rather than a measured rate
- Overdispersion remains, and the weighted R² is correlation-based, not likelihood-based
- **Next:** a multi-year panel model, extra drivers (inequality, weapons, drugs), and the fit measures packaged as a reusable R function

## Run it

Run the scripts in this order: `missing_data_imputation.R` → `outliers_detection_isolation_forest.R` → `eda_bivariate_analysis.R` → `robust_nb_model_setup.R` → `robust_nb_fits_nonscaled.R` → `model_fits_and_plots.R` → `goodness_of_fit_diags.R`.

<details>
<summary><b>R packages and data</b> (click to expand)</summary>

Packages: `robNB`, `mice`, `isotree`, `missForest`, `GGally`, `ggplot2`, `ggrepel`, `dplyr`, `readr`, `purrr`, `psych`, `moments`, `wbacon`, `sandwich`, `lmtest`, `pscl`, `MASS`, `AER`.

The data CSVs are built from the public sources above and are not stored in the repo.

</details>

## Team

Alaa Mohammed Metwally · Enas Tamer Hamdy · Kholoud Khaled Elaraby · **Loubna Saad Ahmed** · Sondos Yehia Ahmed
Supervisor: Dr. Marwah Sabry Siam · Faculty of Economics and Political Science, Cairo University
