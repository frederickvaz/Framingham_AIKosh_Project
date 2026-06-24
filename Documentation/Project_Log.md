# Project Log

## 24 June 2026

Project structure created.

Folders:
- Notebook
- Data
- Models
- Outputs
- Dashboard
- Documentation

Created:
- README.md
- Model_Card.md
- Framingham_ML_Tutorial.Rmd

### Documentation Created

Completed:

* README.md
* Model_Card.md

Prepared:

* Framingham_ML_Tutorial.Rmd skeleton

Status:

Project foundation completed.
Ready to begin Module 1: Problem Introduction.

### Module 1 Completed

Developed:

* Introduction to Cardiovascular Disease
* Importance of Risk Prediction
* Machine Learning in Cardiovascular Research
* Explainable AI Concepts
* Learning Objectives
* Tutorial Workflow

Status:

Module 1 completed.
Ready to begin Module 2: Dataset Exploration.

### Dataset Exploration Completed

Dataset summary generated using skimr.

Key findings:

* Observations: 11,627
* Variables: 39
* Outcome (CVD prevalence): 24.9%
* Missing values present in several variables.

Notable missingness:

* HDLC: 8,600 missing (74.0%)
* LDLC: 8,601 missing (74.0%)
* GLUCOSE: 1,440 missing (12.4%)
* BPMEDS: 593 missing (5.1%)
* TOTCHOL: 409 missing (3.5%)

Dataset confirmed as a longitudinal Framingham cohort dataset containing multiple cardiovascular outcomes and time-to-event variables.

Status:

Ready for Module 2 documentation and exploratory data analysis.

### Module 2 Completed

Completed:

* Dataset overview
* Dataset characteristics
* Variable selection
* Missing data assessment
* Outcome distribution analysis
* Class imbalance assessment
* Exploratory data analysis framework

Key findings:

* Dataset contains 11,627 observations and 39 variables.
* CVD prevalence: 24.9%.
* HDLC and LDLC each contained approximately 74% missing observations.
* Final predictor set restricted to routinely available cardiovascular risk factors.
* Moderate class imbalance identified and will be addressed using SMOTE.

Status:

Modules 1 and 2 completed.
Ready to begin Module 3: Feature Engineering.

### Existing Pipeline Integrated

Copied existing validated project scripts into the AIKosh project structure.

Files integrated:

* 03_model_training_existing_pipeline.R
* 04_threshold_analysis_existing_pipeline.R
* app.R

Purpose:

* Preserve the original validated workflow.
* Ensure consistency between tutorial documentation, model training, threshold analysis, and dashboard implementation.
* Avoid redevelopment of existing code.

Status:

AIKosh project now contains the complete working machine learning pipeline.

### Pipeline Compatibility Check Completed

Verified required execution folders:

- data
- artifacts
- figures

Verified dataset availability:

- data/Framingham Dataset.csv

Status:

Existing model training and dashboard pipeline can be run within the AIKosh project structure without modifying original script paths.

### Module 3 Draft Completed

Completed:

- Data cleaning documentation
- Missing value imputation documentation
- Train-test split documentation
- SMOTE documentation
- Feature scaling documentation
- Reproducibility explanation

Status:

Module 3 documented using the existing validated R pipeline as the source of truth.
Ready to begin Module 4: Model Development.

### Module 4 Completed

Documented model development workflow based on the existing validated R pipeline.

Models documented:

- Logistic Regression
- Random Forest
- Decision Tree
- XGBoost
- SVM
- Neural Network
- kNN
- AdaBoost
- Naive Bayes
- Stacked Model

Status:

Module 4 completed.
Ready to begin Module 5: Model Evaluation and Threshold Analysis.

### Module 5 Completed

Documented model evaluation and threshold analysis based on the existing threshold pipeline.

Included:

- ROC/AUC evaluation
- Confusion matrix evaluation
- Classification metrics
- Fixed threshold interpretation
- Youden threshold analysis
- F1 threshold analysis
- Precision-recall analysis
- Interpretation of modest model performance

Status:

Module 5 completed.
Ready to begin Module 6: Explainable AI.

### Module 6 Completed

Documented explainable AI workflow.

Included:

- SHAP framework
- XGBoost SHAP analysis
- Random Forest SHAP analysis
- Global interpretability
- Local interpretability
- Dashboard integration

Status:

Module 6 completed.
Ready to begin Module 7: Responsible AI.

### Module 7 Completed

Documented responsible AI considerations.

Included:

- Dataset limitations
- Population bias
- Generalizability
- External validation
- Class imbalance considerations
- Explainability and transparency
- Reproducibility
- Clinical deployment considerations
- Ethical considerations

Status:

Module 7 completed.
Ready to prepare Conclusions and References.

### Repository Refactoring Completed

Project structure was reviewed and simplified to improve usability and reproducibility.

Final repository structure:

* Notebook
* Data_Documentation
* Outputs
* Documentation
* Dashboard
* data
* artifacts
* figures

Supporting files:

* README.md
* Model_Card.md
* Framingham_AIKosh_Project.Rproj

Changes implemented:

* Removed redundant empty model folder.
* Simplified documentation hierarchy.
* Separated educational outputs from execution artifacts.
* Preserved compatibility with the validated model training and dashboard pipelines.
* Updated setup paths and project documentation.

Status:

Repository structure finalized.

---

### Pipeline Validation Completed

The complete machine learning workflow was executed successfully within the AIKosh project structure.

Validated scripts:

* Notebook/03_model_training_existing_pipeline.R
* Notebook/04_threshold_analysis_existing_pipeline.R

Artifacts generated successfully:

* model_outputs.rds
* models_bundle.rds
* threshold_artifacts.rds
* ROC artifacts
* SHAP artifacts
* dashboard resources

Generated figures:

* stacked_ROC_thresholds.png
* stacked_PR_thresholds.png

Status:

Pipeline validation completed.

---

### Dashboard Validation Completed

Verified compatibility with the deployed Shiny dashboard.

Dashboard URL:

https://frederick-vaz.shinyapps.io/Framingham_modular/

Verified components:

* Model comparison
* Threshold analysis
* SHAP visualization
* Prediction interface
* Dashboard artifact integration

Status:

Dashboard validated.

---

### AIKosh Version 1.0 Completed

Completed components:

* Tutorial documentation
* Dataset documentation
* Model card
* Repository structure
* Pipeline mapping
* Explainable AI documentation
* Responsible AI documentation
* Dashboard integration
* Reproducibility documentation

Project status:

Framingham AIKosh Tutorial Version 1.0 completed.

Date:

24 June 2026

### Version 1.0 Release

Framingham AIKosh Tutorial Version 1.0 completed and validated.

The repository contains a fully documented, reproducible, and deployable machine learning workflow for cardiovascular disease prediction using the Framingham dataset, including explainable AI, threshold optimization, dashboard deployment, and responsible AI considerations.

Release Date: 24 June 2026
Status: Complete