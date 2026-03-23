# Cardiovascular Risk Prediction in Women Post-Preeclampsia (SAIL Databank)

## Overview
This project is based on my MSc thesis at Swansea University. It investigates long-term cardiovascular risk in women with a history of preeclampsia using population-scale linked electronic health records from the SAIL databank.

## Study Design
- Retrospective e-cohort study
- Population: Women with live births in Wales (from 2010)
- Data sources: GP records, hospital admissions, linked datasets

## Methods
- Feature engineering using Read codes
- Data reshaping using pivot_wider (258 variables)
- Class balancing (1:1 case-control)
- Train-test split (85:15)
- 10-fold cross-validation

## Models
- Logistic Regression
- Decision Trees
- Random Forest

## Key Results
- Random Forest achieved highest performance:
  - Accuracy: 94.82%
  - AUC: 0.97
- Important predictors:
  - Age
  - Smoking
  - Blood pressure
  - Laboratory biomarkers

## Key Insight
Machine learning models, particularly Random Forest, demonstrated strong predictive performance for cardiovascular risk following preeclampsia, highlighting the potential of EHR-based risk stratification in women's health.

## Data Note
Due to governance restrictions, SAIL data cannot be shared. This repository contains reproducible code and methodology only.

## Author
Isinene Onoabhagbe
