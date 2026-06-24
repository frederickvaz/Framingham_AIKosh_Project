# Pipeline Map

## Step 1: Dataset Exploration

Script:

`Notebook/02_data_exploration.R`

### Purpose

* Dataset overview
* Missing data assessment
* Outcome distribution
* Exploratory data analysis

### Outputs

* Missing data tables
* Missing data figures
* Outcome distribution figures

---

## Step 2: Model Development

Script:

`Notebook/03_model_training_existing_pipeline.R`

### Purpose

* Data preprocessing
* Missing value handling
* Train-test split
* Class imbalance correction using SMOTE
* Model training
* Model evaluation
* Stacked ensemble learning
* SHAP analysis
* Artifact generation

### Models

* Logistic Regression
* Random Forest
* Decision Tree
* XGBoost
* Support Vector Machine (SVM)
* k-Nearest Neighbors (kNN)
* Neural Network
* AdaBoost
* Naive Bayes
* Stacked Ensemble Model

### Outputs

* Model artifacts
* Evaluation metrics
* ROC outputs
* SHAP outputs
* Dashboard resources

---

## Step 3: Threshold Analysis

Script:

`Notebook/04_threshold_analysis_existing_pipeline.R`

### Purpose

* Youden threshold optimization
* F1 threshold optimization
* ROC threshold visualization
* Precision–Recall threshold visualization

### Outputs

* Threshold artifacts
* ROC threshold plots
* Precision–Recall threshold plots

---

## Step 4: Dashboard Deployment

Script:

`Dashboard/app.R`

### Purpose

* Interactive model comparison
* ROC exploration
* Threshold exploration
* Explainability visualization
* Individual prediction interface

### Dependencies

* Model artifacts
* Threshold artifacts
* SHAP outputs
* Evaluation outputs

### Live Dashboard

https://frederick-vaz.shinyapps.io/Framingham_modular/

---

## Workflow Summary

Dataset Exploration

→ Feature Engineering and Model Development

→ Model Evaluation

→ Threshold Optimization

→ Explainable AI

→ Dashboard Deployment
