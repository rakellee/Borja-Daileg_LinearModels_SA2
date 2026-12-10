# APM1205 Linear Models | Summative Assessment 2 (SA2)
## Using UCI Concrete Compressive Strength Dataset
## Regression Diagnostics, Collinearity, Model Selection, Averaging, Validation, and Polynomial Regression on Concrete Compressive Strength

**Authors:** Rachelle Erika D. Borja & Kristine Arllaine S. Daileg  
**Course:** APM1205 – Linear Models  
**Assessment:** Formative Assessment 7 — Model Selection, Averaging, and Validation
**Date:** December 10, 2026

---

## Project Description & Research Problem

High-performance concrete (HPC) strength is governed by nonlinear hydration kinetics and compositional interactions among hydraulic binders, supplementary cementitious materials, water content, chemical admixtures, aggregates, and curing time. Accurate prediction of **concrete compressive strength** (in megapascals, MPa) from mix-design proportions and curing age supports structural safety, cost optimization, and cement reduction through industrial byproducts like blast furnace slag and fly ash.

This repository contains the complete, reproducible statistical analysis for **Summative Assessment 2 (SA2)** in **APM1205 – Linear Models**. Using the **UCI Concrete Compressive Strength Dataset**, the study integrates:
1. Dataset exploration, distributional checks, and pre-selection sample partitioning;
2. Initial multiple linear regression estimation via Ordinary Least Squares (OLS);
3. Unusual and influential observation diagnostics (studentized residuals, leverage, Cook's distance, DFFITS, DFBETAS, and sensitivity analysis);
4. Classical assumption diagnostics (normality, heteroscedasticity, nonlinearity, CR plots), `log(Age)` respecification, and HC3 robust standard errors;
5. Multicollinearity assessment (correlation matrix, VIF, eigenvalues, condition indices, and variance-decomposition proportions);
6. Exhaustive all-subsets model selection across $2^8 = 256$ candidate models using Adjusted $R^2$, Mallows' $C_p$, LOOCV ($\text{PRESS}/n$), 10-Fold CV, GCV, AIC, $\text{AIC}_c$, and BIC;
7. BIC-based Bayesian Model Averaging (BMA) under symmetric Occam's Window ($\Delta\text{BIC} \le 6$);
8. Independent sample-splitting confirmatory validation on an untouched holdout set; and
9. Nested polynomial and second-order response-surface regression (`Cement` and `Age`) with conditional partial slopes and 2D/3D surface visualizations.

---

## Dataset Source

- **Dataset:** Concrete Compressive Strength Dataset
- **Repository:** UCI Machine Learning Repository — [https://archive.ics.uci.edu/dataset/165/concrete+compressive+strength](https://archive.ics.uci.edu/dataset/165/concrete+compressive+strength)
- **DOI:** `10.24432/C5PK67`
- **Local Compiled File:** `data/Concrete_Compressive_Strength_Dataset.xlsx` (contains 4 sheets: `Full_Dataset`, `Training_515`, `Validation_515`, and `Variable_Dictionary`)
- **Size & Completeness:** $N = 1,030$ observations, 8 quantitative explanatory variables, 1 continuous response variable (`Strength`), and 0 missing values.

| Variable (Code) | Original UCI Name | Role | Units |
| :--- | :--- | :--- | :--- |
| `Strength` ($Y$) | Concrete compressive strength | Response | MPa |
| `Cement` ($X_1$) | Cement (component 1) | Explanatory | $\text{kg/m}^3$ |
| `Slag` ($X_2$) | Blast Furnace Slag (component 2) | Explanatory | $\text{kg/m}^3$ |
| `FlyAsh` ($X_3$) | Fly Ash (component 3) | Explanatory | $\text{kg/m}^3$ |
| `Water` ($X_4$) | Water (component 4) | Explanatory | $\text{kg/m}^3$ |
| `Superplasticizer` ($X_5$) | Superplasticizer (component 5) | Explanatory | $\text{kg/m}^3$ |
| `CoarseAgg` ($X_6$) | Coarse Aggregate (component 6) | Explanatory | $\text{kg/m}^3$ |
| `FineAgg` ($X_7$) | Fine Aggregate (component 7) | Explanatory | $\text{kg/m}^3$ |
| `Age` ($X_8$) | Age | Explanatory | Days (1–365) |

---

## Summary of Key Results

| Assessment Part | Key Findings |
| :--- | :--- |
| **Part I – Exploration & Split** | Pre-selection 50/50 random split (`set.seed(1205)`): Training $n = 515$, Validation $n = 515$. Zero missing values; valid zero-inflation in optional admixtures (`Slag` 45.0%, `FlyAsh` 56.3%, `Superplasticizer` 37.1%); clear concavity in `Age`. |
| **Part II – Initial OLS ($n = 515$)** | $R^2 = 0.6482$, Adj. $R^2 = 0.6426$, RSE $= 10.1219\text{ MPa}$, $F(8, 506) = 116.53$ ($p < 0.0001$). |
| **Part III – Influence Diagnostics** | 0 Bonferroni outliers ($\vert{}t_i\vert{} > 3.9292$); 0 major-influence cases ($D_i > 0.5$, max $D_i = 0.1024$). All 515 cases retained since the 35 observations with $D_i > 4/n = 0.0078$ reflect extreme-age mixes distorted by linear `Age`. |
| **Part IV – Respecification & HC3** | CR plots pinpoint `Age` curvature. Replacing `Age` with `log(Age)` raises $R^2$ from $0.6482$ to **$0.8331$**, drops RSE from $10.1219$ to **$6.9708\text{ MPa}$**, improves BIC by **$384.2$** points, and restores residual normality (Shapiro–Wilk $W = 0.9961, p = 0.2363$). HC3 robust SEs confirm all significant OLS effects remain significant. |
| **Part V – Collinearity** | $1\text{ m}^3$ mixture volume constraint creates moderate collinearity across ingredients (VIF $5.699$ to $7.756$; max condition number $\kappa = 8.79$ on PC8), while `logAge` is nearly orthogonal ($\text{VIF} = 1.047$). |
| **Part VI – Model Selection** | All $2^8 = 256$ subsets evaluated. `log(Age)` dominates linear `Age` (cutting Best-BIC $\text{PRESS}/n$ from $105.892$ to $50.094$). Adj. $R^2$, $C_p$, LOOCV, GCV, AIC, and $\text{AIC}_c$ favor $k = 7$; **BIC** selects parsimonious $k = 5$ (`Cement`, `Slag`, `FlyAsh`, `Water`, `logAge`; $\text{BIC}_{\min} = 3507.422$, 10-Fold CV MSE $= 49.993$). |
| **Part VII – Model Averaging (BMA)** | Occam's Window ($\Delta\text{BIC} \le 6$) retains 3 models with posterior weights $0.6150$ ($k=5$), $0.2599$ ($k=7$), and $0.1251$ ($k=6$, `+FineAgg`). Core 5 predictors have $\text{PIP} = 1.0000$; BMA vs. single best BIC prediction correlation $r = 0.9998$ (mean abs. diff $= 0.2382\text{ MPa}$). |
| **Part VIII – Validation ($n = 515$)** | Locked $k = 5$ `log(Age)` model achieves Out-of-Sample RMSE $= \mathbf{7.4427\text{ MPa}}$, MAE $= 5.7659\text{ MPa}$, $R^2_{\text{OOS}} = \mathbf{0.7959}$. Confirmatory refit confirms $R^2 = 0.7993$ ($F(5, 509) = 405.52, p < 0.0001$) and significance ($p < 0.0001$) with stable slopes for all 5 predictors. |
| **Part IX – Polynomial & Interaction** | Nested `Cement` & `Age` models confirm strong quadratic curvature (M1 $\to$ M2: $F = 65.188, p < 0.0001$; $R^2: 0.3554 \to 0.4866$), significant `Cement × Age` interaction (M2 $\to$ M4: $F = 6.062, p = 0.0141$), and cubic `Age^3` improvement (M2 $\to$ M3: $F = 127.430, p < 0.0001$). Mean-centering removes nonessential polynomial collinearity while preserving marginality. |

---

## Repository Structure

```text
.
├── data/
│   └── Borja-Daileg_LinearModels_SA2.Rmd           # Complete R Markdown source file
│   └── Borja-Daileg_LinearModels_SA2.R             # Standalone R script exporting all tables & figures
│   └── Borja-Daileg_LinearModels_FA7.html          # Rendered HTML report
├── data/
│   └── Concrete_Compressive_Strength_Dataset.xlsx  # Compiled 4-sheet UCI dataset
├── output/
│   ├── figures/                                    # High-resolution plots (fig01 to fig12 .png)
│   └── tables/                                     # Exported tables (table01 to table26 .csv & .png + all 256 models)
├── output/
│   └── Borja-Daileg_LinearModels_FA7.html          # Rendered PDF report
└── README.md                                       # Project title, problem, dataset, packages & reproduction guide
```

---

## Software & Packages Used

- **Software:** R ($\ge 4.2$) and RStudio
- **LaTeX Distribution (for PDF knitting):** TinyTeX (`tinytex::install_tinytex()`)
- **R Packages:** `tidyverse`, `readxl`, `writexl`, `knitr`, `car`, `lmtest`, `sandwich`, `gridExtra`, `grid`

Install all required packages in R:
```r
install.packages(c(
  "tidyverse", "readxl", "writexl", "knitr",
  "car", "lmtest", "sandwich", "gridExtra", "grid"
))
```

---

## Instructions for Reproducing the Results

### Automatic Dataset Loading (Offline & Online Compatible)
Both `Borja-Daileg_LinearModels_SA2.Rmd` and `Borja-Daileg_LinearModels_SA2.R` check for `data/Concrete_Compressive_Strength_Dataset.xlsx` first and load it locally when present. If the `data/` folder is not present, both files automatically download and extract the original dataset from the UCI Machine Learning Repository into a temporary directory. All random splits and 10-fold cross-validation partitions use `set.seed(1205)`.

### Option A: Knit the R Markdown Report (`.Rmd` → `.pdf`)
1. Clone or download this repository.
2. Open `Borja-Daileg_LinearModels_SA2.Rmd` in **RStudio** (in **Source** mode).
3. Click **Knit → Knit to PDF** (or **Knit to HTML**) to reproduce all tables, diagnostic plots, regression surfaces, and statistical interpretations end-to-end.

### Option B: Run the Standalone R Script (`Borja-Daileg_LinearModels_SA2.R`)
1. Open `Borja-Daileg_LinearModels_SA2.R` in **RStudio**.
2. Click **Source** (or run `source("Borja-Daileg_LinearModels_SA2.R")` in the R Console).
3. All 26 formatted tables (`.csv` and `.png`), `all_subsets_256_logAge_models.csv`, and 12 high-resolution figures (`.png`) will be generated under `output/tables/` and `output/figures/`.

---

## References

- Fox, J., & Weisberg, S. (2019). *An R Companion to Applied Regression* (3rd ed.). Sage Publications.
- Raftery, A. E. (1995). Bayesian model selection in social research. *Sociological Methodology*, 25, 111–163.
- Yeh, I.-C. (1998). Modeling of strength of high-performance concrete using artificial neural networks. *Cement and Concrete Research*, 28(12), 1797–1808.
- Yeh, I.-C. (1998). *Concrete Compressive Strength* [Dataset]. UCI Machine Learning Repository. [https://doi.org/10.24432/C5PK67](https://doi.org/10.24432/C5PK67).
