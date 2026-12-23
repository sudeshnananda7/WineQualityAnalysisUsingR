# Wine Quality Analysis Using R

Statistical analysis and classification of 6,497 Portuguese red and white wines, based on 11 physicochemical properties and a sensory quality score. The project was carried out in R for the *Introduction to Data Science* module at Hochschule Emden/Leer (Summer Semester 2025).

## Key Results

| Task | Method | Result |
| --- | --- | --- |
| Good vs. bad wine | Logistic regression | 84.9% accuracy, AUC 0.927 |
| Red vs. white wine | Logistic regression (70/30 split) | 99.2% accuracy, AUC 0.993 |
| Red-wine quality | Multiple linear regression (1,599 wines) | R² 0.36, p < 2.2e-16 |
| Alcohol: red vs. white | Welch two-sample t-test | Significant difference, p = 0.004 |
| Feature reduction | Maximum-likelihood factor analysis, Varimax | 2 factors, 49.4% of variance |

**Main findings:** higher alcohol and sulphates raise the odds of a wine being rated "good". Higher volatile acidity strongly lowers them.

## Tasks

1. **Descriptive statistics and exploration.** Summary statistics, skewness and outlier detection for all variables.
2. **Hypothesis testing.** Checks for normality and equal variances, then a Welch t-test on alcohol content (red vs. white).
3. **Multiple regression.** Predicting red-wine quality from 11 chemical predictors, with diagnostic plots.
4. **Classification.** Logistic regression for good (quality ≥ 8) vs. bad (quality ≤ 4) wines, evaluated with a confusion matrix and ROC curve.
5. **Colour prediction.** Classifying red vs. white wines from chemistry alone.
6. **Factor analysis.** KMO adequacy test, parallel analysis and maximum-likelihood extraction with Varimax rotation.

## Dataset

- **Source:** Wine Quality dataset (Cortez et al., 2009), UCI Machine Learning Repository
- **Size:** 6,497 samples (1,599 red, 4,898 white)
- **Variables:** fixed acidity, volatile acidity, citric acid, residual sugar, chlorides, free and total sulphur dioxide, density, pH, sulphates, alcohol, quality (0–10), variety (red/white)

## Repository Structure

```
├── Code/
│   ├── wine.csv               # Dataset (6,497 wines)
│   ├── wine_analysis.R        # Main analysis script (Tasks 1–6)
│   └── ProjectAssignment.R    # Assignment script
├── Report/
│   ├── Data Science.tex       # LaTeX report source
│   ├── Data Science.pdf       # Final report
│   └── bib                    # Bibliography
├── Images/                    # Plots and task outputs
└── README.md
```

The full report with all plots and interpretations is in [`Report/Data Science.pdf`](Report/Data%20Science.pdf).

## How to Run

1. Install R (4.x) and, optionally, RStudio.
2. Install the required packages:
   ```r
   install.packages(c("tidyverse", "psych", "car", "caret", "pROC", "e1071",
                      "nortest", "factoextra", "gridExtra", "scales",
                      "viridis", "RColorBrewer"))
   ```
3. Open `Code/wine_analysis.R`, set the working directory to the `Code` folder (so the script finds `wine.csv`) and run it:
   ```r
   setwd("path/to/WineQualityAnalysisUsingR/Code")
   source("wine_analysis.R")
   ```

## Tools

R (tidyverse, psych, car, caret, pROC, factoextra) · RStudio · LaTeX

## Authors

Sudeshna Nanda and Urvi Mudliar, M.Eng. Business Intelligence and Data Analytics, Hochschule Emden/Leer

## Reference

Cortez, P., Cerdeira, A., Almeida, F., Matos, T., & Reis, J. (2009). Modeling wine preferences by data mining from physicochemical properties. *Decision Support Systems*, 47(4), 547–553.
