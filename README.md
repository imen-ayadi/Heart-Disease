# Heart Disease Prediction (R)

Statistical analysis and classification of 270 patient records to predict the presence of heart disease, with a Shiny app for exploring the data.

## Problem

Given 13 clinical measurements per patient (age, sex, chest-pain type, blood pressure, cholesterol, maximum heart rate, ST depression, number of vessels, thallium test, and others), predict whether heart disease is present or absent.

## Approach

The analysis lives in `Heart_Disease_prediction.Rmd` (rendered to `Heart_Disease_prediction.html`):

1. **Data description and quality checks** — variable types, descriptive statistics, missing values.
2. **Exploratory analysis** — univariate distributions, bivariate plots, chi-squared test of independence between sex and diagnosis, correlation heat map.
3. **Multivariate analysis** — principal component analysis (FactoMineR), with the elbow and Kaiser criteria to choose components.
4. **Unsupervised learning** — hierarchical clustering (Ward) and k-means, validated with `clValid`.
5. **Supervised learning** — logistic regression with variable selection, and a decision tree (`rpart`) tuned on the complexity parameter.

## Results

| Model | Test accuracy |
| --- | --- |
| Logistic regression | 79.63% |
| Decision tree | 75.93% |

Logistic regression was retained as the final model. With 270 records, results should be read as indicative; a cross-validated estimate would be more reliable than a single train/test split.

## Repository structure

```
Heart_Disease_Prediction.csv      Dataset (270 rows, 14 columns)
Heart_Disease_prediction.Rmd      Full analysis
Heart_Disease_prediction.html     Rendered report
heart/app.R                       Shiny app: data exploration, PCA, clustering
```

## How to run

Requires R (4.x) and these packages:

```r
install.packages(c("shiny", "ggplot2", "dplyr", "tidyr", "FactoMineR",
                   "Factoshiny", "factoextra", "caret", "clValid",
                   "dendextend", "pROC", "randomForest", "rms",
                   "rpart", "rpart.plot"))
```

Open the project in RStudio (`DM_prject.Rproj`), then:

- **Report:** knit `Heart_Disease_prediction.Rmd`.
- **App:** run `shiny::runApp("heart")`.

The report reads `Heart_Disease_Prediction.csv` from the project root; the app reads it from the parent folder of `heart/`.

## Data

The dataset is the public *Heart Disease Prediction* dataset (derived from the UCI Statlog heart data), commonly distributed on Kaggle.

## Tools

R, R Markdown, Shiny, FactoMineR, factoextra, caret, rpart, clValid, pROC, ggplot2.
