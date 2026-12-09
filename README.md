@@ -0,0 +1,89 @@
<p align="center"><img src="assets/banner.png" alt="Beyond the Crime Scene" width="100%"></p>

<p align="center">
  <img src="https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white">
  <img src="https://img.shields.io/badge/robust%20negative%20binomial-7a0c0c">
  <img src="https://img.shields.io/badge/Cairo%20University-graduation%20project-555">
</p>

**Question:** what drives homicide rates across countries, when a handful of extreme countries would otherwise distort the answer?

**Answer in one line:** crime levels and unemployment push homicide rates up, lower corruption pulls them down, and a robust negative binomial model keeps Brazil, India and Mexico from steering the result.

📄 [Read the full report (PDF)](https://drive.google.com/file/d/1uQoTuSWt61VcrpG57D5HyhS4adTeuX8m/view?usp=drive_link)

---

## 🎯 Results

<img src="assets/result_cards.png" width="100%">

<img src="assets/significance.png" width="100%">

Robust NB with a `log(population)` offset, Tukey tuning `c.beta = 4`, `c.sigma = 3`. Robust weighted R² **0.82**, overdispersion **0.53**. Temperature and food insecurity² are not significant.

## 🌍 The data

107 countries, 2021. A few countries dominate the counts, which is why a robust model is needed.

<img src="assets/world_map.png" width="100%">

<img src="assets/top5_countries.png" width="100%">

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

## 🔬 Method

<img src="assets/pipeline.png" width="100%">

**1. Missing values** were confirmed to be missing at random and imputed with MICE (CART).

<img src="assets/missing.png" width="100%">

**2. Outliers:** Isolation Forest (200 trees, threshold 0.65) flagged only **Afghanistan**. It was kept, and the robust model down-weights it.

**3. Variable selection:** Lasso kept 5 of 10 candidates.

<img src="assets/lasso.png" width="100%">

**4. Model choice:** Poisson is overdispersed and plain NB is pulled by extreme countries, so the robust NB (`nb.glm.rob`) down-weights them instead of deleting them. Tuning constants and squared transformations were compared on fit, overdispersion and the number of significant predictors.

<img src="assets/tuning.png" width="100%">

<img src="assets/transformations.png" width="100%">

## ✅ Fit

<img src="assets/fitted_vs_observed.png" width="100%">

Most countries sit near the equality line. **South Africa** is over-predicted; **Mexico** and **Myanmar** received zero weight.

## ⚠️ Limitations
- 107 observations limit how many predictors the model can support
- Cross-sectional data: associations, not causation
- The crime index is perception-based, not a measured rate
- Overdispersion remains, and the weighted R² is correlation-based, not likelihood-based

## 🚀 Next steps
- Extend to several years with a panel model
- Add drivers that were unavailable (inequality, weapons, drugs)
- Package the custom goodness-of-fit measures as a reusable R function

## ▶️ Run it
Run the scripts in this order: `missing_data_imputation.R` → `outliers_detection_isolation_forest.R` → `eda_bivariate_analysis.R` → `robust_nb_model_setup.R` → `robust_nb_fits_nonscaled.R` → `model_fits_and_plots.R` → `goodness_of_fit_diags.R`.

Packages: `robNB`, `mice`, `isotree`, `missForest`, `GGally`, `ggplot2`, `ggrepel`, `dplyr`, `readr`, `purrr`, `psych`, `moments`, `wbacon`, `sandwich`, `lmtest`, `pscl`, `MASS`, `AER`
The data CSVs are not in the repo. They are built from public sources (UNODC, World Bank, Transparency International, Numbeo, UNDP, Our World in Data).

## 👥 Team
Alaa Mohammed Metwally · Enas Tamer Hamdy · Kholoud Khaled Elaraby · **Loubna Saad Ahmed** · Sondos Yehia Ahmed
Supervisor: Dr. Marwah Sabry Siam
