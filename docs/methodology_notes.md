# Methodology Notes

Supporting detail for the heart-attack risk logistic regression project.\
Canonical script: **`main.R`**; Summary for readers: **`README.md`**.

## 1. Data source and coding assumptions

The dataset was provided  **without a variable dictionary**. Column names match the widely used Cleveland / UCI-style heart-disease schema, so the following coding was assumed. If an official course dictionary differs, that document overrides these labels.

| **Variable** | **Role** | **Assumed meaning** |
| :---: | :---: | :---: |
| `age` | Continuous | Age (years) |
| `sex` | Categorical | 0 = female, 1 = male |
| `cp` | Categorical | Chest pain: 0 = typical angina, 1 = atypical angina, 2 = non-anginal, 3 = asymptomatic |
| `trtbps` | Continuous | Resting blood pressure (mmHg) |
| `chol` | Continuous | Serum cholesterol (mg/dL) |
| `fbs` | Categorical | Fasting blood sugar \> 120 mg/dL (1 = true, 0 = false) |
| `restecg` | Categorical | Resting ECG: 0 = normal, 1 = ST-T abnormality, 2 = LV hypertrophy |
| `thalachh` | Continuous | Maximum heart rate achieved |
| `exng` | Categorical | Exercise-induced angina (1 = yes, 0 = no) |
| `oldpeak` | Continuous | ST depression induced by exercise relative to rest |
| `slp` | Categorical | Slope of peak exercise ST segment |
| `caa` | Categorical | Number of major vessels (0–3; 4 treated as anomalous) |
| `thall` | Categorical | Thalassemia status: 1 = fixed defect, 2 = normal, 3 = reversible defect (0 = missing/invalid) |
| `output` | Target | 1 = higher heart-attack chance, 0 = lower |

## 2. Data preparation

| **Step** | **Action** | **Rationale** |
| :---: | :---: | :---: |
| Missing values | Checked; none in raw file | Confirms “clean” claim |
| Duplicates | 1 exact duplicate removed | Avoid double-counting |
| `thall == 0` | Set to NA and rows dropped (n = 2) | Invalid / missing code in this schema |
| `caa == 4` | Collapsed into 3 | Rare level outside usual 0–3 range; stabilizes GLM |
| `restecg == 2` | Merged into 0 (normal) | Very few LVH cases; sparse cells hurt estimation |
| Factors | Labelled for readable EDA and model output | Interpretation |

Analysis sample after cleaning: **n =300**.

## 3. Class imbalance

- Prevalence = **54% high risk / 46% low risk** (majority/minority ratio = 1.2).
- This is **mild**. Primary approach: fit on natural class frequencies and **tune the decision threshold**.
- Optional alternative demonstrated in code: class weights in `glm()`.

## 4. Exploratory analysis

### Continuous predictors

Reported: mean, median, SD, IQR, CV, min/Q1/Q3/max, skewness, and means/SDs **by outcome**.

### Categorical predictors

Contingency tables vs `output`, plus association tests:

- **Chi-square (χ²):** tests whether the table pattern could arise by chance under independence. Suitable when cell counts are large enough.
- **Fisher’s exact test:** same question, computed exactly; used when any cell count is \< 5 (sparse tables), where χ² approximations are unreliable.

### EDA takeaways (this extract)

1. High-risk patients tend to show **higher** max heart rate (`thalachh`) and **lower** ST depression (`oldpeak`).
2. Chest pain type (`cp`) and vessel count (`caa`) are strongly linked to outcome.
3. Exercise-induced angina (`exng`) and `thall` separate risk well.
4. Fasting blood sugar (`fbs`) is a weak separator (often dropped by AIC).
5. More males than females in the sample; interpret sex effects cautiously.
6. Cholesterol has a right tail (values \> 400) — check leverage via Cook’s distance.

---

## 5. Modelling pipeline

### Split and scaling

- **75% train / 25% test**, `set.seed(42)`.
- Continuous predictors standardised with **training** mean and SD only, then the same parameters applied to the test set (avoids leakage).
- Factors and the outcome are not scaled.

### Model

- Family: `binomial(link = "logit")`.
- Start from a full model on training data.
- **Backward stepwise selection by AIC** for a more parsimonious model.

Typical retained structure (seed-dependent): sex, cp, trtbps, thalachh, exng, oldpeak, caa, thall (age/chol/fbs/restecg/slp often dropped by AIC).

---

## 6. Diagnostics

| **Check** | **What it tells you** | **Rule of thumb used here** |
| :---: | :---: | :---: |
| McFadden pseudo-R² | Improvement vs null model | \~0.2–0.4 often called strong; this fit was higher (\~0.54 on train) |
| Likelihood-ratio χ² | Overall model significance vs null | Report statistic, df, p-value |
| VIF / GVIF | Multicollinearity | Flag adjusted GVIF ≳ 2–5 |
| Cook’s distance | Influential training points | Screen at **4/n** (cut-off of 1 is rarely hit in GLM) |

Diagnostics describe the **training fit**. Performance claims use the **test set**.

---

## 7. Classification metrics

Positive class = high risk (`output = 1`).

| **Metric** | **Formula idea** |
| :---: | :---: |
| Accuracy | (TP + TN) / N |
| Recall (sensitivity) | TP / (TP + FN) |
| Specificity | TN / (TN + FP) |
| FPR | 1 − specificity |
| Precision | TP / (TP + FP) |
| F1 | Harmonic mean of precision and recall |

Confusion matrices are produced at thresholds **0.25, 0.50, 0.75**.\
Full indicator set is reported at **0.50** as required by the brief.

## 8. ROC, AUC, and threshold choice

- **ROC** plots true positive rate vs false positive rate across all thresholds.
- **AUC** summarises ranking quality (test AUC = 0.91 in the seeded run).
- Default **0.50** ignores asymmetric costs (missing a high-risk case vs extra follow-up).

Selection rules used in `main.R`:

1. **Youden’s J** = sensitivity + specificity − 1 → balanced operating point (\~0.59).
2. **Screening rule** = maximise recall subject to specificity ≥ 0.60 → lower cut-off (\~0.31).
3. Screening score (0.7\\times\\text{Recall} + 0.3\\times\\text{Specificity}) as a weighted alternative.

**Recommendation for this use case:** prefer the screening threshold when false negatives are costly; use Youden when equal weight is given to both error types; always still report 0.50.

## 9. Reproducibility

```
set.seed(42)
source("main.R")
```

Figures → `figures_improved/`.\
Do not rely on `.RData` / `.Rhistory` for results; rerun the script from the Excel file.
