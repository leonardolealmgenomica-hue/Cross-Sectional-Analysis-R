# Cross-Sectional Study Analysis in R 📊🔬

A comprehensive toolkit for epidemiological and statistical analysis of cross-sectional medical data using R. This project demonstrates best practices in data cleaning, descriptive statistics, and predictive modeling for health sciences.

## Project Overview
This repository contains a full pipeline for analyzing observational data. It focuses on the relationship between metabolic markers (ALT, Triglycerides) and clinical outcomes (Cirrhosis) in a simulated cohort of patients.

## Key Features
- **Professional Table 1 Generation:** Advanced cross-tabulation and summary statistics using the `arsenal` package.
- **Scientific Visualization:**
    - High-quality Boxplots (ALT vs. Cirrhosis).
    - Publication-ready Pie Charts and Stacked Bar Plots.
    - Standardized error bars and theme configurations (Lancet-style).
- **Advanced Statistical Testing:**
    - Post-hoc analysis for numerical and categorical variables.
    - Implementation of non-parametric tests (Kruskal-Wallis).
- **Predictive Modeling:** Binary Logistic Regression for clinical outcome prediction.

## Directory Structure
- `1_Actividad_Plots_Box_Pie_Bar.R`: Main visualization script.
- `1_CrossTab_arsenal_adavanced.R`: Table 1 and summary statistics logic.
- `2_Post-hoc variables numericas.R`: Numerical post-hoc comparisons.
- `3_Post-hoc variables categoricas.R`: Categorical post-hoc comparisons.
- `4_regresion_logisticaBinaria.R`: Logistic regression modeling.
- `0_BASE_HIV_Fake.sav`: Simulated clinical dataset (SPSS format).

## Requirements
- **R** (Version 4.0+)
- Key Libraries: `tidyverse`, `arsenal`, `ggplot2`, `finalfit`, `foreign`, `dplyr`.

## Usage
1. Open the R project.
2. Load the data using `foreign::read.spss()`.
3. Run the analysis scripts sequentially or according to your research needs.

## Author
- **Leal-Mercado L.**
- *Bioinformatics and Clinical Data Analyst*

---
*Note: This repository uses simulated data ("Fake HIV") for educational and demonstration purposes.*
