# 👥 Employee Turnover Prediction

![R](https://img.shields.io/badge/R-276DC3?style=flat-square&logo=r&logoColor=white) ![Machine Learning](https://img.shields.io/badge/Machine_Learning-FF6F00?style=flat-square) ![caret](https://img.shields.io/badge/caret-grey?style=flat-square) ![randomForest](https://img.shields.io/badge/randomForest-grey?style=flat-square) ![Plotly](https://img.shields.io/badge/Plotly-3F4F75?style=flat-square&logo=plotly&logoColor=white)

## Overview
An HR analytics project that predicts which employees are likely to leave and identifies the main drivers of attrition, so HR can act before people quit.

**Business question:** Who is at risk of leaving, and what factors (satisfaction, workload, salary, promotion) drive turnover?

## Data
Employee dataset (`Employee.csv`) with satisfaction level, last evaluation, number of projects, average monthly hours, tenure, work accidents, promotions in the last 5 years, department, salary band, and the target `left`.

## Approach
1. **EDA:** distribution plots for every feature and interactive Plotly charts (turnover by department, salary, accidents, promotions, satisfaction)
2. **Feature relevance:** **Cramér's V** heatmap for categorical variables and proportion analysis against the target
3. **Feature importance:** Random Forest and Decision Tree
4. **Modeling:** train/validation/holdout split to compare classifiers fairly
5. **Evaluation:** confusion matrices with sensitivity and specificity for the 'left' class

## Models
- Logistic Regression
- Naive Bayes
- k-Nearest Neighbors
- Decision Tree
- Random Forest (feature importance)

## Repository contents
| File | Description |
|---|---|
| `EMPLOYEE TURNOVER.R` | Full analysis and modeling script |
| `EMPLOYEE TURNOVER.docx` | Project report |
| `Praveen Ratikindi 1 ppt.pptx` | Presentation deck |

## How to run
1. Install R (4.x) and RStudio.
2. Open `EMPLOYEE TURNOVER.R`. Missing packages are listed at the top of the script.
3. Point the `read.csv()` path at your local copy of the dataset, then run the script top to bottom.

---
*Author: [Praveen](https://github.com/praveenprojectsgit). Data Analyst · Data Engineer · Full-Stack AI Engineer*
