# Heart Attack Risk Prediction (Logistic Regression)

## Task

Given patient-level cardiac features, make a logistic regression model that predicts patients chances of getting a heart attack (outcome = 1). Present descriptive statistics, and confusion matrices of thresholds 0.25, 0.5 and 0.75. Show the ROC-AUC curve. 

(This project has been redone with AI)

## Dataset

| **Item** | **Detail** |
| :---: | :---: |
| File | `Dataset.xlsx` |
| Source | Provided for coursework; schema assumed to follow the Cleveland / UCI-style heart-disease layout ([UCI Heart Disease](https://archive.ics.uci.edu/ml/datasets/Heart+Disease)) |
| Size | 303 rows × 14 columns (300 used after cleaning) |
| Target | `output`: 0 = lower risk, 1 = higher risk |
| Balance | 54% high risk / 46% low risk (mild; no resampling used) |

Full coding notes: [`docs/methodology_notes.md`](docs/methodology_notes.md).

## Method (short)

1. Integrity checks → drop 1 duplicate; recode rare / invalid factor levels
2. Descriptive analysis + association tests (χ² / Fisher)
3. 75/25 train–test split (`set.seed(42)`); standardise continuous predictors using **train** mean/SD only
4. Full binomial GLM → backward stepwise by AIC
5. Diagnostics: McFadden R², likelihood-ratio test, VIF, Cook’s distance
6. Test-set metrics, confusion matrices (0.25 / 0.50 / 0.75), ROC/AUC, threshold sweep

## Key results (test set, seed 42)

| **Metric** | **Value** |
| :---: | :---: |
| AUC | 0.91 |
| Accuracy @ 0.50 | 83% |
| Recall @ 0.50 | 88% |
| Specificity @ 0.50 | 77% |
| Precision @ 0.50 | 81% |
| F1 @ 0.50 | 0.84 |
| McFadden R² (train fit) | 0.54 |

**Threshold recommendation**

- **Screening (0.31):** prioritise recall (missed high-risk cases are costly), with specificity floored at ≥ 0.60
- **Youden (0.59):** balanced sensitivity / specificity for a neutral operating point
- Always report the required **0.50** metrics, then justify any alternative cut-off

## How to run

```
# From the project root in R / RStudio
source("main.R")
```

Or from a terminal:

```
Rscript main.R
```

Figures are written to `figures_improved/`.

### Packages

`readxl`, `dplyr`, `tidyr`, `ggplot2`, `gridExtra`, `patchwork`, `car`, `pROC`, `corrplot`, `scales`\
(missing packages are installed automatically by `main.R`).

## Repository layout

```
.
├── README.md
├── main.R                 # end-to-end analysis
├── Dataset.xlsx           # input data
├── docs/
│   └── methodology_notes.md
├── figures_improved/      # generated plots
└── report.md              # working notes
```

## Limitations

- Small sample given.
- Due to lack of variable description, similar datasets were found from UCI-style documentation.

## Outcome

A reproducible logistic risk model with honest hold-out metrics (test **AUC = 0.91**). Default threshold 0.50 is a useful baseline, but screening use favours a lower cut-off (0.31) when false negatives matter more; Youden (\~0.59) suits equal error costs.
