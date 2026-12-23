# Postpartum Haemorrhage Prediction Modelling

## Project Overview

This project focuses on the development and cross-country validation of admission-based prediction models for postpartum haemorrhage (PPH) using multi-country cohort data.

The study explores the application of statistical modelling and three other more complex machine learning approaches to predict PPH risk using maternal and pregnancy-related characteristics available at hospital admission.

## Research Objectives

- Develop prediction models for postpartum haemorrhage.
- Evaluate and compare the predictive performance of statistical and machine learning approaches.
- Assess model transportability across different countries.
- Investigate model discrimination and calibration.

## Methods

**Statistical modelling**
- Logistic regression
- LASSO regression

**Machine learning**
- Random Forest
- XGBoost
- Support Vector Machine (SVM)

**Model validation and evaluation**
- Leave-One-Country-Out (LOCO) cross-validation
- Receiver Operating Characteristic (ROC) curves and AUC
- Precision-Recall curves
- Calibration assessment
- Brier score
- Decision curve analysis

## Programming and Tools

- R
- tidyverse
- glmnet
- randomForest
- xgboost
- e1071
- ggplot2
- pROC

## Repository Structure

The repository will contain:

- R scripts for data management and statistical analysis
- Prediction model development workflows
- Model validation and performance evaluation
- Documentation of analytical methods

## Data Availability

The original study dataset is not included in this repository due to data access and sharing restrictions.

Where feasible, synthetic data will be provided for demonstration purposes. Synthetic data and illustrative results will not represent the original study findings.

## Reproducibility

This repository aims to document the analytical workflow and promote transparent and reproducible epidemiological research.

## Author

Yiping Lyu  
MSc Public Health Sciences (Epidemiology)  
Karolinska Institutet, Sweden
