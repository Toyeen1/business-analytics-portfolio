# Hospital Readmission Propensity Model

**Tools:** R (glmnet, xgboost, caret, pROC, MLmetrics), PowerPoint

## Overview

A predictive modeling project for a diabetic-patient population, built around a scenario for a hospital's data science team. The goal: identify which patients are most likely to be readmitted within 30 days of discharge, so care teams can intervene proactively rather than reactively. The dataset combined hospital, medication, and patient records across roughly 7,500 patients and 44 variables.

## Approach

- Merged three source datasets (hospital, medications, patient demographics) on a shared patient identifier
- Cleaned and engineered features, including consolidating hundreds of raw ICD diagnosis codes into clinically meaningful categories (e.g. infection-related conditions) to make them usable as model inputs
- Built and evaluated a classification pipeline (feature scaling, encoding, imputation, variance/collinearity filtering) before training
- Evaluated model performance using confusion matrices, accuracy, and ROC/AUC
- Surfaced the top 100 highest-risk patients from the test set as a practical output the care team could act on
- Backed the analysis with a literature review connecting the model's risk factors (prior hospitalizations, admission source, insulin use, comorbidity count) to published clinical research

## Impact framing

The project explicitly ties the technical model back to three stakeholder groups: patients (quality of life, complication risk), medical staff (workload, burnout), and healthcare cost (readmissions cost the U.S. healthcare system an estimated $52.4 billion annually).

## Files

- `eda_and_modeling.R` — full EDA, feature engineering, and modeling pipeline
- `readmission_proposal_deck.pptx` — stakeholder-facing presentation covering problem statement, methodology, cohort analysis, model evaluation, and recommendations
- `clinical_insights_summary.docx` — supporting literature review connecting findings to published clinical research

## Notes

This was completed as part of graduate coursework in business analytics.
