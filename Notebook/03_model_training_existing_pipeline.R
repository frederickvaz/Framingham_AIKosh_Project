
# model_training.R
# CVD Risk Prediction – Framingham Heart Study Dataset (End-to-End pipeline, with imputation + SHAP)
# Investigator: Dr. Frederick Vaz, Goa Medical College


library(here)
set.seed(42)

# ---- Libraries ----
pkgs <- c(
  "tidyverse","smotefamily","caret","pROC","corrplot","GGally",
  "randomForest","xgboost","e1071","class","nnet","rpart","rpart.plot",
  "glmnet","yardstick","officer","flextable","cowplot","PRROC",
  "iml","mlr","SHAPforxgboost"
)
ins <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(ins)) install.packages(ins)
invisible(lapply(pkgs, library, character.only = TRUE))

# ---- IO ----
dir.create("data", showWarnings = FALSE)
dir.create("artifacts", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# Read dataset available from:https://www.kaggle.com/datasets/shreyjain601/framingham-heart-study?select=Framingham+Dataset.csv. 

df <- read.csv("data/Framingham Dataset.csv")

# Keep variables (HDLC/LDLC removed)
risk_vars <- c(
  "AGE","SEX","TOTCHOL",
  "SYSBP","DIABP","BMI","HEARTRTE","GLUCOSE","CIGPDAY",
  "CURSMOKE","DIABETES","BPMEDS","PREVHYP","CVD"
)

df <- df %>% dplyr::select(all_of(risk_vars))
df$CVD <- factor(df$CVD, levels = c(0,1), labels = c("No","Yes"))

# ---- Train / Test split (learn imputer on TRAIN only) ----
set.seed(123)
idx  <- caret::createDataPartition(df$CVD, p = 0.7, list = FALSE)
train <- df[idx, ]
test  <- df[-idx, ]

########
# 2) SIMPLE, REPRODUCIBLE IMPUTATION (mean/num, mode/cat)
########
impute_mode <- function(x) {
  ux <- unique(x[!is.na(x)])
  if (length(ux) == 0) return(NA)
  ux[which.max(tabulate(match(x, ux)))]
}

build_imputer <- function(d, outcome = "CVD") {
  d_no_y <- d %>% dplyr::select(-all_of(outcome))
  num_cols <- names(d_no_y)[sapply(d_no_y, is.numeric)]
  chr_cols <- names(d_no_y)[sapply(d_no_y, is.character)]
  fac_cols <- names(d_no_y)[sapply(d_no_y, is.factor)]
  
  numeric_means <- vapply(d_no_y[num_cols], function(z) mean(z, na.rm = TRUE), numeric(1))
  char_modes    <- vapply(d_no_y[chr_cols], impute_mode, character(1))
  fac_modes     <- vapply(d_no_y[fac_cols], function(z) as.character(impute_mode(z)), character(1))
  fac_levels    <- lapply(d_no_y[fac_cols], levels)
  
  list(
    outcome = outcome,
    numeric_means = numeric_means,
    char_modes    = char_modes,
    fac_modes     = fac_modes,
    fac_levels    = fac_levels,
    features      = setdiff(names(d), outcome) # training feature order
  )
}

apply_imputer <- function(d, imp) {
  d <- d
  # numeric -> mean
  for (nm in names(imp$numeric_means)) if (nm %in% names(d)) {
    if (!is.numeric(d[[nm]])) d[[nm]] <- suppressWarnings(as.numeric(d[[nm]]))
    d[[nm]][is.na(d[[nm]])] <- imp$numeric_means[[nm]]
  }
  # character -> mode
  for (nm in names(imp$char_modes)) if (nm %in% names(d)) {
    d[[nm]] <- as.character(d[[nm]])
    d[[nm]][is.na(d[[nm]])] <- imp$char_modes[[nm]]
  }
  # factor -> mode (preserve train levels)
  for (nm in names(imp$fac_modes)) if (nm %in% names(d)) {
    lv <- imp$fac_levels[[nm]]
    mo <- imp$fac_modes[[nm]]
    d[[nm]] <- as.character(d[[nm]])
    d[[nm]][is.na(d[[nm]])] <- mo
    d[[nm]] <- factor(d[[nm]], levels = lv)
  }
  d
}

# ---- Learn & apply imputer ----
imputer   <- build_imputer(train, outcome = "CVD")
train_imp <- apply_imputer(train, imputer)
test_imp  <- apply_imputer(test,  imputer)

# ensure target as factor
train_imp$CVD <- factor(train_imp$CVD, levels = c("No","Yes"))
test_imp$CVD  <- factor(test_imp$CVD,  levels = c("No","Yes"))

# Save imputer + features for the app
saveRDS(imputer, file = "artifacts/imputer.rds")
saveRDS(imputer$features, file = "artifacts/features.rds")

########
# 3) SMOTE on imputed TRAIN
########
sm <- smotefamily::SMOTE(
  X = train_imp[, -which(names(train_imp)=="CVD")],
  target = train_imp$CVD, K = 5
)
train_smote <- sm$data; names(train_smote)[ncol(train_smote)] <- "CVD"
train_smote$CVD <- factor(train_smote$CVD, levels = c("No","Yes"))

# use imputed test downstream
test <- test_imp

#########
# 4) Helpers
#########
get_pos_prob <- function(p, positive = "Yes") {
  if (is.vector(p)) as.numeric(p)
  else if (is.matrix(p)) {
    if (!is.null(colnames(p)) && positive %in% colnames(p)) as.numeric(p[,positive, drop = TRUE])
    else as.numeric(p[,2, drop = TRUE])
  } else stop("Unknown prediction object type.")
}

normalize_df <- function(df) {
  num <- sapply(df, is.numeric)
  df[, num] <- lapply(df[, num, drop=FALSE], function(x) (x - min(x)) / (max(x) - min(x) + 1e-9))
  df
}

##########
# 5) Base models (fit on SMOTE train)
##########
model_logit <- glm(CVD ~ ., data = train_smote, family = binomial())
model_rf    <- randomForest(CVD ~ ., data = train_smote)
model_tree  <- rpart(CVD ~ ., data = train_smote, method = "class")

x_train <- model.matrix(CVD ~ . -1, data = train_smote)
y_train <- as.numeric(train_smote$CVD) - 1
x_test  <- model.matrix(CVD ~ . -1, data = test)

dtrain <- xgb.DMatrix(x_train, label = y_train)
model_xgb <- xgb.train(
  params = list(objective="binary:logistic", eval_metric="auc", max_depth=4, eta=0.1),
  data = dtrain, nrounds = 150, verbose = 0
)

model_svm  <- svm(CVD ~ ., data = train_smote, probability = TRUE)
model_nn   <- nnet(CVD ~ ., data = train_smote, size = 5, decay = 0.1, maxit = 200, trace = FALSE)
if (!requireNamespace("ada", quietly = TRUE)) install.packages("ada")
library(ada)
model_ada  <- ada(CVD ~ ., data = train_smote, iter = 100, nu = 0.1, type = "discrete")
model_nb   <- naiveBayes(CVD ~ ., data = train_smote)

# ---- Test-set probabilities ----
prob_logit <- predict(model_logit, test, type = "response")
prob_rf    <- predict(model_rf,   test, type = "prob")[,"Yes"]
prob_tree  <- predict(model_tree, test, type = "prob")[,"Yes"]
prob_xgb   <- predict(model_xgb,  x_test)
prob_svm   <- attr(predict(model_svm, test, probability = TRUE), "probabilities")[,"Yes"]
prob_nn    <- as.vector(predict(model_nn, newdata = test, type = "raw"))

# kNN (scaled by train_smote stats)
train_scaled <- normalize_df(train_smote); test_scaled <- normalize_df(test)
pred_knn <- class::knn(
  train = train_scaled[, setdiff(names(train_scaled),"CVD")],
  test  = test_scaled[,  setdiff(names(test_scaled), "CVD")],
  cl    = train_scaled$CVD, k = 5, prob = TRUE
)
prob_knn <- ifelse(pred_knn == "Yes", attr(pred_knn, "prob"), 1 - attr(pred_knn, "prob"))

# ada + NB probs already above
p_ada_raw <- predict(model_ada, test, type = "prob"); prob_ada <- get_pos_prob(p_ada_raw, "Yes")
prob_nb   <- predict(model_nb,  test, type = "raw")[,"Yes"]

##########
# 6) Stacking (OOF for meta)
##########
set.seed(42)
K <- 5
folds <- createFolds(train_smote$CVD, k = K)
oof <- data.frame(idx = seq_len(nrow(train_smote)), CVD = train_smote$CVD,
                  logit=NA, rf=NA, tree=NA, xgb=NA, svm=NA, nn=NA, knn=NA, ada=NA, nb=NA)

for (k in seq_along(folds)) {
  val <- folds[[k]]; tr <- setdiff(seq_len(nrow(train_smote)), val)
  trd <- train_smote[tr, ]; vld <- train_smote[val, ]
  
  m_log <- glm(CVD ~ ., data = trd, family = binomial())
  oof$logit[val] <- predict(m_log, vld, type = "response")
  
  m_rf  <- randomForest(CVD ~ ., data = trd)
  oof$rf[val] <- predict(m_rf, vld, type = "prob")[,"Yes"]
  
  m_tr  <- rpart(CVD ~ ., data = trd, method = "class")
  oof$tree[val] <- predict(m_tr, vld, type = "prob")[,"Yes"]
  
  xx_tr <- model.matrix(CVD ~ . -1, data = trd)
  yy_tr <- as.numeric(trd$CVD) - 1
  xx_vl <- model.matrix(CVD ~ . -1, data = vld)
  md_xg <- xgb.train(
    params = list(objective="binary:logistic", eval_metric="auc", max_depth=4, eta=0.1),
    data = xgb.DMatrix(xx_tr, label = yy_tr), nrounds = 150, verbose = 0
  )
  oof$xgb[val] <- predict(md_xg, xx_vl)
  
  md_svm <- svm(CVD ~ ., data = trd, probability = TRUE)
  oof$svm[val] <- attr(predict(md_svm, vld, probability = TRUE), "probabilities")[,"Yes"]
  
  md_nn <- nnet(CVD ~ ., data = trd, size = 5, decay = 0.1, maxit = 200, trace = FALSE)
  oof$nn[val] <- as.vector(predict(md_nn, vld, type = "raw"))
  
  tr_s <- normalize_df(trd); vl_s <- normalize_df(vld)
  pk <- class::knn(
    train = tr_s[, setdiff(names(tr_s),"CVD")],
    test  = vl_s[, setdiff(names(vl_s),"CVD")],
    cl    = tr_s$CVD, k = 5, prob = TRUE
  )
  oof$knn[val] <- ifelse(pk == "Yes", attr(pk, "prob"), 1 - attr(pk, "prob"))
  
  md_ada <- ada(CVD ~ ., data = trd, iter = 100, nu = 0.1, type = "discrete")
  pr_a   <- predict(md_ada, vld, type = "prob")
  oof$ada[val] <- get_pos_prob(pr_a, "Yes")
  
  md_nb  <- naiveBayes(CVD ~ ., data = trd)
  oof$nb[val] <- predict(md_nb, vld, type = "raw")[,"Yes"]
}
stopifnot(!anyNA(oof))

meta_fit  <- glm(CVD ~ logit+rf+tree+xgb+svm+nn+knn+ada+nb, data = oof, family = binomial())
meta_test <- data.frame(logit=prob_logit, rf=prob_rf, tree=prob_tree, xgb=prob_xgb,
                        svm=prob_svm, nn=prob_nn, knn=prob_knn, ada=prob_ada, nb=prob_nb)
prob_stacked <- as.vector(predict(meta_fit, meta_test, type = "response"))

############
# 7) AUCs, tables & plots for dashboard
############
get_auc <- function(y, p) { r <- pROC::roc(y, p); list(roc = r, auc = pROC::auc(r)) }
auc_list <- list(
  Logistic     = get_auc(test$CVD, prob_logit),
  RandomForest = get_auc(test$CVD, prob_rf),
  DecisionTree = get_auc(test$CVD, prob_tree),
  XGBoost      = get_auc(test$CVD, prob_xgb),
  SVM          = get_auc(test$CVD, prob_svm),
  NeuralNet    = get_auc(test$CVD, prob_nn),
  kNN          = get_auc(test$CVD, prob_knn),
  AdaBoost     = get_auc(test$CVD, prob_ada),
  NaiveBayes   = get_auc(test$CVD, prob_nb),
  Stacked      = get_auc(test$CVD, prob_stacked)
)

model_probs <- list(
  Logistic=prob_logit, RandomForest=prob_rf, DecisionTree=prob_tree,
  XGBoost=prob_xgb, SVM=prob_svm, NeuralNet=prob_nn, kNN=prob_knn,
  AdaBoost=prob_ada, NaiveBayes=prob_nb, Stacked=prob_stacked
)

get_metrics <- function(true, prob, th=0.5) {
  true <- factor(true, levels = c("No","Yes"))
  pred <- factor(ifelse(prob >= th, "Yes","No"), levels = c("No","Yes"))
  cm <- caret::confusionMatrix(pred, true, positive = "Yes")
  tibble::tibble(
    Accuracy  = unname(cm$overall["Accuracy"]),
    Precision = yardstick::precision_vec(truth = true, estimate = pred, estimator="binary", event_level = "second"),
    Recall    = yardstick::recall_vec(truth = true, estimate = pred, estimator="binary", event_level = "second"),
    F1        = yardstick::f_meas_vec(truth = true, estimate = pred, beta=1, estimator="binary", event_level = "second"),
    MCC       = yardstick::mcc_vec(truth = true, estimate = pred, estimator="binary", event_level = "second")
  )
}

auc_table_df <- do.call(rbind, lapply(names(model_probs), function(m){
  pr <- model_probs[[m]]; aa <- pROC::auc(pROC::roc(test$CVD, pr))
  cbind(data.frame(Model=m, AUC=round(as.numeric(aa),3)),
        round(as.data.frame(get_metrics(test$CVD, pr, 0.5)),3))
})) %>% tibble::as_tibble()

roc_df <- do.call(rbind, lapply(names(auc_list), function(m){
  rr <- auc_list[[m]]$roc
  data.frame(Model=m, FPR=rev(1 - rr$specificities), TPR=rev(rr$sensitivities))
}))
roc_ggplot <- ggplot(roc_df, aes(FPR, TPR, color = Model)) +
  geom_line(linewidth = 1.1) +  # replaced size with linewidth
  geom_abline(lty = "dashed", color = "gray50") +
  labs(
    title = "ROC Curves - All Models",
    x = "False Positive Rate (1 - Specificity)",
    y = "Sensitivity"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

roc_ggplot

conf_df <- do.call(rbind, lapply(names(model_probs), function(m){
  pr <- model_probs[[m]]; pred <- ifelse(pr >= 0.5, "Yes","No")
  as.data.frame(table(Actual = test$CVD, Predicted = factor(pred, levels=c("No","Yes")))) %>% mutate(Model=m)
}))
conf_plot <- ggplot(conf_df, aes(Actual, Predicted, fill = Freq)) +
  geom_tile(color="white") + geom_text(aes(label=Freq), size=4) +
  scale_fill_gradient(low="#D6EAF8", high="#1F618D") +
  facet_wrap(~ Model, ncol=3) + labs(title="Confusion Matrices by Model") + theme_minimal(12)

conf_plot

##########
# 8) SHAP COMPUTATION & ARTIFACTS
##########
# XGBoost SHAP
sh_xgb <- SHAPforxgboost::shap.values(xgb_model = model_xgb, X_train = x_train)
shap_importance_xgb <- data.frame(
  feature    = names(sh_xgb$mean_shap_score),
  importance = as.numeric(sh_xgb$mean_shap_score),
  row.names  = NULL
) %>% dplyr::arrange(dplyr::desc(importance))

shap_barplot <- ggplot(shap_importance_xgb,
                       aes(x = reorder(feature, importance), y = importance)) +
  geom_col(fill = "#2E86C1") +
  coord_flip() +
  labs(title = "Mean |SHAP| per Feature (XGBoost)", x = "Feature", y = "Mean |SHAP|") +
  theme_minimal(base_size = 12)

shap_barplot

saveRDS(shap_barplot,         "artifacts/shap_barplot.rds")
saveRDS(shap_importance_xgb,  "artifacts/shap_values_xgb.rds")

# Random Forest SHAP (iml) – sampled for speed
X_rf <- test %>% dplyr::select(-CVD)
y_rf <- as.numeric(test$CVD) - 1

predictor_rf <- Predictor$new(model = model_rf, data = X_rf, y = y_rf, type = "prob", class = "Yes")
set.seed(2024)
n_rf <- min(50, nrow(X_rf))
idx_rf <- sample.int(nrow(X_rf), n_rf)
shap_values_rf <- lapply(idx_rf, function(i) {
  sh <- Shapley$new(predictor_rf, x.interest = X_rf[i, , drop = FALSE])
  out <- sh$results; out$observation <- i; out
})
shap_df_rf <- dplyr::bind_rows(shap_values_rf)

shap_importance_rf <- shap_df_rf %>%
  dplyr::group_by(feature) %>%
  dplyr::summarise(importance = mean(abs(phi), na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(importance))

shap_barplot_rf <- ggplot(shap_importance_rf,
                          aes(x = reorder(feature, importance), y = importance)) +
  geom_col(fill = "#28B463") +
  coord_flip() +
  labs(title = "Mean |SHAP| per Feature (Random Forest)", x = "Feature", y = "Mean |SHAP|") +
  theme_minimal(base_size = 12)

saveRDS(shap_barplot_rf,     "artifacts/shap_barplot_rf.rds")
saveRDS(shap_importance_rf,  "artifacts/shap_values_rf.rds")

##########
# 9) Save core artifacts for dashboard

saveRDS(list(train_smote=train_smote, test=test, model_probs=model_probs,
             prob_stacked=prob_stacked, auc_list=auc_list),
        file = "artifacts/model_outputs.rds")
saveRDS(auc_table_df, "artifacts/auc_table_df.rds")
saveRDS(roc_ggplot,   "artifacts/roc_ggplot.rds")
saveRDS(conf_plot,    "artifacts/conf_plot.rds")

########
# 10) EXTRA EDA ARTIFACTS (updated variable lists w/o HDLC/LDLC)
#########
dat <- df  # original (pre-split) but with dropped HDLC/LDLC

continuous_vars <- c("AGE","TOTCHOL","SYSBP","DIABP","BMI","HEARTRTE","GLUCOSE","CIGPDAY")
categorical_vars <- c("SEX","CURSMOKE","DIABETES","BPMEDS","PREVHYP")

hist_continuous <- dat %>%
  dplyr::select(dplyr::all_of(c(continuous_vars, "CVD"))) %>%
  tidyr::pivot_longer(-CVD) %>%
  ggplot2::ggplot(ggplot2::aes(x = value, fill = CVD)) +
  ggplot2::geom_histogram(bins = 30, alpha = 0.6, position = "identity") +
  ggplot2::facet_wrap(~ name, scales = "free", ncol = 3) +
  ggplot2::labs(title = "Continuous Predictors (Full Data)", x = NULL, y = "Count") +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(legend.position = "bottom")

bar_categorical <- dat %>%
  dplyr::select(dplyr::all_of(c(categorical_vars, "CVD"))) %>%
  tidyr::pivot_longer(-CVD) %>%
  ggplot2::ggplot(ggplot2::aes(x = value, fill = CVD)) +
  ggplot2::geom_bar(position = "dodge") +
  ggplot2::facet_wrap(~ name, scales = "free", ncol = 3) +
  ggplot2::labs(title = "Categorical Predictors (Full Data)", x = NULL, y = "Count") +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(legend.position = "bottom")

raw_test <- head(test, 50)

saveRDS(hist_continuous, "artifacts/hist_continuous.rds")
saveRDS(bar_categorical, "artifacts/bar_categorical.rds")
saveRDS(raw_test,        "artifacts/raw_test.rds")

message("Extra dashboard artifacts saved to ./artifacts")

#########
# 11) PREDICTION BUNDLE (for Shiny predictor tab)
#########
# Column order for XGBoost
xgb_cols <- colnames(x_train)

# Numeric columns for kNN scaling (no HDLC/LDLC)
numeric_cols <- continuous_vars

# Min/Max from train_smote for numeric scaling (for future kNN predictions)
minmax <- lapply(train_smote[, numeric_cols, drop = FALSE], function(x) {
  c(min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE))
})

# Recreate kNN training matrix scaled with those min/max
normalize_vec <- function(x, mn, mx) (x - mn) / (mx - mn + 1e-9)
train_scaled_predict <- train_smote
for (nm in numeric_cols) {
  mm <- minmax[[nm]]
  train_scaled_predict[[nm]] <- normalize_vec(train_scaled_predict[[nm]], mm["min"], mm["max"])
}
knn_train_x <- train_scaled_predict[, setdiff(names(train_scaled_predict), "CVD"), drop = FALSE]
knn_train_y <- train_scaled_predict$CVD

# Categorical levels to enforce
cat_levels <- list(
  SEX       = levels(train_smote$SEX),
  CURSMOKE  = levels(train_smote$CURSMOKE),
  DIABETES  = levels(train_smote$DIABETES),
  BPMEDS    = levels(train_smote$BPMEDS),
  PREVHYP   = levels(train_smote$PREVHYP),
  CVD       = levels(train_smote$CVD)
)

# Optional thresholds (if computed previously by threshold_analysis.R)
thr_art <- if (file.exists("artifacts/threshold_artifacts.rds")) readRDS("artifacts/threshold_artifacts.rds") else NULL
th_youden <- if (!is.null(thr_art) && !is.null(thr_art$th_youden)) thr_art$th_youden else 0.5
th_f1     <- if (!is.null(thr_art) && !is.null(thr_art$th_f1))     thr_art$th_f1     else 0.5

# Bundle everything required for inference
models_bundle <- list(
  # base models
  model_logit = model_logit,
  model_rf    = model_rf,
  model_tree  = model_tree,
  model_xgb   = model_xgb,
  model_svm   = model_svm,
  model_nn    = model_nn,
  model_ada   = model_ada,
  model_nb    = model_nb,
  # meta-learner
  meta_fit    = meta_fit,
  # schema / preprocessing
  # risk_vars matches training features (no HDLC/LDLC)
  risk_vars   = setdiff(risk_vars, "CVD"),
  numeric_cols = numeric_cols,
  cat_levels   = cat_levels,
  xgb_cols     = xgb_cols,
  minmax       = minmax,
  knn_train_x  = knn_train_x,
  knn_train_y  = knn_train_y,
  # thresholds
  th_youden = as.numeric(th_youden),
  th_f1     = as.numeric(th_f1)
)

saveRDS(models_bundle, file = "artifacts/models_bundle.rds")
message("Saved artifacts/models_bundle.rds for the prediction app.")

message("Saved artifacts in ./artifacts")

