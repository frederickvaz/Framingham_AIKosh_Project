# Model Card

## Model Name

Explainable Machine Learning Models for Cardiovascular Disease Prediction Using the Framingham Heart Study Dataset

## Version

Version 1.0

## Intended Use

This project was developed for educational and research purposes. The models are intended to demonstrate an end-to-end machine learning workflow, including data preprocessing, model development, threshold optimization, explainable AI, and dashboard deployment.

## Intended Users

* Medical Students
* Public Health Students
* Epidemiologists
* Health Data Scientists
* Healthcare Researchers
* AI Researchers

## Dataset

Framingham Heart Study Dataset

Source: Kaggle (Framingham Heart Study)

Observations: 11,627

Outcome Variable:

* Cardiovascular Disease (CVD)

## Input Features

* AGE
* SEX
* TOTCHOL
* HDLC
* LDLC
* SYSBP
* DIABP
* BMI
* HEARTRTE
* GLUCOSE
* CURSMOKE
* CIGPDAY
* BPMEDS
* PREVHYP
* DIABETES

## Models Included

Base Models:

* Logistic Regression
* Random Forest
* Decision Tree
* XGBoost
* Support Vector Machine
* Neural Network
* k-Nearest Neighbors
* AdaBoost
* Naive Bayes

Ensemble Model:

* Stacked Logistic Regression Meta-Learner

## Performance Evaluation

Model performance was assessed using:

* Area Under the ROC Curve (AUC)
* Accuracy
* Sensitivity
* Specificity
* Precision
* Recall
* F1 Score
* Matthews Correlation Coefficient (MCC)
* Balanced Accuracy

Threshold optimization was performed using:

* Youden Index
* Maximum F1 Score

## Explainability

Model interpretability was assessed using:

* Feature Importance Analysis
* SHAP (SHapley Additive exPlanations)

Implemented for:

* XGBoost
* Random Forest

## Dashboard Deployment

A Shiny dashboard was developed to support:

* Model comparison
* ROC analysis
* Threshold exploration
* SHAP visualization
* Individual prediction demonstration

## Limitations

* Developed using a single cohort dataset.
* External validation has not been performed.
* Performance may not generalize to other populations.
* The Framingham cohort may not represent contemporary clinical populations.
* Class imbalance was addressed using SMOTE, which may not fully replicate real-world distributions.

## Ethical Considerations

* Models are intended for educational and research purposes only.
* Predictions should not be used for direct clinical decision-making.
* Human clinical judgment should always take precedence over algorithmic predictions.
* Explainability does not guarantee correctness and should be interpreted alongside model performance and validation results.

## Responsible AI Statement

This project incorporates principles of responsible AI through transparent documentation, reproducible workflows, explainability analyses, threshold evaluation, and discussion of dataset limitations and generalizability.
