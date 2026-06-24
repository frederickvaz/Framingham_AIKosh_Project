# Variable Selection Rationale

## Candidate Variables

The Framingham dataset contains demographic, behavioral, clinical, laboratory, and cardiovascular outcome variables collected through longitudinal follow-up.

## Variables Selected for Model Development

The following variables were selected because they represent established and routinely measured cardiovascular risk factors commonly available in clinical practice:

### Demographic Factors

* AGE
* SEX

### Behavioral Factors

* CURSMOKE
* CIGPDAY

### Clinical and Biological Factors

* TOTCHOL
* SYSBP
* DIABP
* BMI
* HEARTRTE
* GLUCOSE
* DIABETES
* BPMEDS
* PREVHYP

## Outcome Variable

* CVD

The outcome variable indicates whether a participant experienced a cardiovascular disease event during the follow-up period.

## Variables Excluded

Several variables were excluded because they represent prior cardiovascular disease, cardiovascular outcomes, or time-to-event information that would not be available when making a prospective prediction.

Examples include:

### Prior Disease Variables

* PREVCHD
* PREVAP
* PREVMI
* PREVSTRK

### Cardiovascular Outcome Variables

* ANGINA
* HOSPMI
* MI_FCHD
* ANYCHD
* STROKE
* DEATH
* HYPERTEN

### Time-to-Event Variables

* TIMEAP
* TIMEMI
* TIMEMIFC
* TIMECHD
* TIMESTRK
* TIMECVD
* TIMEDTH
* TIMEHYP

### Administrative Variables

* RANDID
* PERIOD
* TIME

Including these variables would introduce information leakage and artificially inflate predictive performance because they contain information related to future outcomes or prior cardiovascular events.

## Variables Not Included in the Final Model

Although HDL cholesterol (HDLC) and LDL cholesterol (LDLC) are clinically relevant cardiovascular risk factors, they were not included in the final machine learning pipeline because of substantial missingness within the dataset. Excluding these variables improved data completeness and simplified model deployment while retaining clinically meaningful predictors.

## Rationale

The objective was to develop a clinically relevant and reproducible cardiovascular disease prediction model using routinely available demographic, behavioral, and clinical risk factors. The selected predictors are commonly collected in primary care and public health settings, enhancing the potential applicability and interpretability of the resulting models.
