# Credit Risk Classification — German Credit Dataset (R)

Binary classification of credit risk using supervised learning methods in R. The project covers the full machine learning pipeline: data cleaning, exploratory analysis, class imbalance treatment, model training, and evaluation.

## Objective

Predict whether a loan applicant is a **good** or **bad** payer based on socioeconomic and financial features, using the classic German Credit dataset.

## Pipeline

### 1. Data Loading & Cleaning
- CSV ingestion with type inference
- Removal of irrelevant row-index column
- Character columns converted to factors; binary variables identified automatically

### 2. Exploratory Data Analysis
- Boxplots of credit amount (log-transformed) and loan duration by risk class
- Age distribution histograms by risk
- Sex × Risk frequency and percentage bar charts (`ggplot2`)
- Key finding: 70/30 class imbalance (good/bad payers)

### 3. Preprocessing
- Log transformation of `Credit.amount` to handle right skew
- Missing value imputation via **MICE** (Predictive Mean Matching, m=5)
- Manual encoding: Sex (male→0, female→1), Risk (bad→0, good→1)

### 4. Class Imbalance Treatment
Three strategies compared:
- No adjustment (baseline)
- **Undersampling** of majority class
- **Oversampling** of minority class

### 5. Models

| Model | Package |
|---|---|
| Decision Tree | `rpart` + `rpart.plot` |
| Random Forest | `randomForest` |
| K-Nearest Neighbors | `class` |

### 6. Evaluation
- Confusion matrix, Accuracy, Sensitivity, Specificity
- ROC curve and AUC per model and balancing strategy
- Cross-validation via `caret`

**Baseline results (no balancing):**
- Accuracy: 0.683 | Sensitivity: 0.188 | Specificity: 0.917 | AUC: 0.62

## Dataset

**German Credit Data** — 1,000 applicants, 10 features.  
Source: [UCI Machine Learning Repository](https://archive.ics.uci.edu/ml/datasets/statlog+(german+credit+data))  
File: `german_credit_data.csv`

## Tech Stack

| Package | Purpose |
|---|---|
| `randomForest` | Random Forest classifier |
| `rpart` / `rpart.plot` | Decision tree + visualization |
| `class` | KNN classifier |
| `caret` | Cross-validation and metrics |
| `mice` | Missing value imputation |
| `ggplot2` | EDA visualizations |
| `dplyr` / `magrittr` | Data manipulation |

## Repository Structure

```
Credit-Risk-Classification-R/
├── Codigo_exposicion.r
├── german_credit_data.csv
├── Riesgo_Crediticio.pdf
└── README.md
```

## Report

`Riesgo_Crediticio.pdf` contains the full written analysis with EDA findings, model comparison, and conclusions on the effect of class imbalance treatment.

## Author

**Nazareno Martinez Folica** — Data Science Student, Universidad Católica Argentina  
GitHub: [@nazarenofolica](https://github.com/nazarenofolica)
