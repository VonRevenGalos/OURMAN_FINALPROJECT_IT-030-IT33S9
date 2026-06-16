
# A Data Analytics Approach to Predicting Mental Health Conditions Among University Students

**IT 030 - Data Analytics Final Project**
Technological Institute of the Philippines - Quezon City

## Team Members
- Cano, Jessierhy Mae B. (Leader)
- De Leon, Sophia Anne R.
- Duenas, James Roi L.
- Galos, Von Reven G.

**Instructor:** Mr. Juvert Delos Reyes
**Section:** IT33S9

## Project Overview
This project applies data analytics and machine learning techniques to predict mental health conditions (anxiety, stress, depression) among university students using two publicly available datasets.

## Datasets
| Dataset | Source | Records | Variables |
|---------|--------|---------|-----------|
| Bangladeshi University Students Mental Health | [Kaggle](https://www.kaggle.com/datasets/mohsenzergani/bangladeshi-university-students-mental-health) | 1,974 | 41 |
| College Students' Mental Health Data | [Mendeley](https://data.mendeley.com/datasets/9tj726d4p5/1) | 100 | 29 |

## How to Run

### Prerequisites
- R (version 4.0 or higher)
- RStudio

### Step 1: Clone the repository
```bash
git clone https://github.com/YOUR_USERNAME/DataAnalytics.git
```

### Step 2: Open the project in RStudio
Open RStudio and set the working directory to the cloned folder.

### Step 3: Run the analysis
Open `Final_Project.R` and run the entire script. It will:
- Automatically install any missing packages
- Clean both datasets
- Generate all EDA figures (Figures 27-34)
- Train Decision Tree and Random Forest models (Figures 36-42)
- Save model results for the dashboard

### Step 4: Launch the dashboard
```r
shiny::runApp("app.R")
```

## Project Structure
```
DataAnalytics/
├── Kaggle_Raw_data.csv              # Raw Kaggle dataset
├── Kaggle_clean_data.csv            # Cleaned Kaggle dataset
├── Mendeleycleaned_metnalhealth_data.csv  # Cleaned Mendeley dataset
├── Final_Project.R                  # Main analysis script (Phases 2-4)
├── app.R                            # Shiny dashboard (Phase 5)
├── Initial.R                        # Kaggle cleaning script (standalone)
├── MendeleyCleaned.R                # Mendeley cleaning script (standalone)
├── model_accuracy.csv               # Model results for dashboard
├── var_importance_anxiety.csv       # Anxiety variable importance
├── var_importance_depression.csv    # Depression variable importance
├── Figure_27_Prevalence.png         # EDA figures
├── Figure_28_Gender.png
├── Figure_29_YearLevel.png
├── Figure_30_Correlation.png
├── Figure_31_CGPA.png
├── Figure_32_Scholarship.png
├── Figure_33_Mendeley_Distribution.png
├── Figure_34_Mendeley_Correlation.png
├── Figure_36_DecisionTree.png       # Model figures
├── Figure_37_DT_ConfusionMatrix.png
├── Figure_38_RF_ConfusionMatrix.png
├── Figure_39_RF_Importance.png
├── Figure_40_ModelComparison.png
├── Figure_41_Depression_RF.png
├── Figure_42_Depression_Importance.png
└── README.md
```

## R Packages Used
tidyverse, janitor, naniar, corrplot, gridExtra, scales, caret, rpart, rpart.plot, randomForest, shiny, shinydashboard, plotly, DT

## References
- Mohsen-Zergani, M. (2024). University students mental health. Kaggle.
- Huang, X. (2025). College Students' Mental Health Data. Mendeley Data, V1.
- American Psychological Association. (2022). Student mental health is in crisis.
- Auerbach, R. P., et al. (2018). WHO World Mental Health Surveys International College Student project.
- Yang, H., et al. (2022). Academic stress and mental well-being in college students.
