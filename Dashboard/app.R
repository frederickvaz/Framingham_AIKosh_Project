# app.R
# Framingham CVD Dashboard + Predict (Stacked Model) —
# ---- Packages (no runtime installs on shinyapps.io) ----
pkgs <- c(
  "shiny","ggplot2","dplyr","DT","plotly","shinythemes","shinyWidgets",
  "pROC","PRROC","yardstick","caret",
  "xgboost","e1071","nnet","rpart","randomForest","class","ada"
)

missing <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(missing)) {
  stop(
    "Missing packages not installed locally: ",
    paste(missing, collapse = ", "),
    "\nPlease install them locally, then redeploy:\ninstall.packages(c(",
    paste(sprintf('\"%s\"', missing), collapse = ", "),
    "))",
    call. = FALSE
  )
}
invisible(lapply(pkgs, library, character.only = TRUE))

# ---- Safe readers ----
safe_read <- function(path) if (file.exists(path)) readRDS(path) else NULL
stop_if_null <- function(obj, msg) if (is.null(obj)) stop(msg, call. = FALSE) else obj

# ---- Load core artifacts ----
auc_table_df  <- safe_read("artifacts/auc_table_df.rds")
roc_ggplot    <- safe_read("artifacts/roc_ggplot.rds")
conf_plot     <- safe_read("artifacts/conf_plot.rds")
model_outputs <- safe_read("artifacts/model_outputs.rds")
stop_if_null(model_outputs, "Missing artifacts/model_outputs.rds. Please run model_training.R first.")

# Optional thresholds
thr_art <- safe_read("artifacts/threshold_artifacts.rds")
if (is.null(thr_art)) thr_art <- safe_read("artifacts/stack_thresholds.rds")

# Optional EDA/SHAP
hist_continuous <- safe_read("artifacts/hist_continuous.rds")
bar_categorical <- safe_read("artifacts/bar_categorical.rds")
shap_xgb_bar    <- safe_read("artifacts/shap_barplot.rds")
shap_rf_bar     <- safe_read("artifacts/shap_barplot_rf.rds")
raw_test        <- safe_read("artifacts/raw_test.rds")
if (is.null(raw_test)) raw_test <- head(model_outputs$test, 50)

# ---- Unpack model outputs ----
test         <- model_outputs$test
auc_list     <- model_outputs$auc_list
model_probs  <- model_outputs$model_probs
prob_stacked <- model_outputs$prob_stacked

# ---- Threshold helpers (stacked) ----
get_stack_youden <- function() {
  if (is.null(thr_art)) return(0.5)
  if (!is.null(thr_art$stacked$youden)) return(as.numeric(thr_art$stacked$youden))
  if (!is.null(thr_art$th_youden))      return(as.numeric(thr_art$th_youden))
  0.5
}
get_stack_f1 <- function() {
  if (is.null(thr_art)) return(0.5)
  if (!is.null(thr_art$stacked$f1)) return(as.numeric(thr_art$stacked$f1))
  if (!is.null(thr_art$th_f1))      return(as.numeric(thr_art$th_f1))
  0.5
}
get_f1_curve <- function() {
  if (!is.null(thr_art$f1_curve_stacked)) return(thr_art$f1_curve_stacked)
  if (!is.null(thr_art$f1_curve))         return(thr_art$f1_curve)
  data.frame(threshold = numeric(0), f1 = numeric(0))
}
stack_th_youden <- get_stack_youden()
stack_th_f1     <- get_stack_f1()
f1_curve_df     <- get_f1_curve()

# ---- Metric helpers ----
compute_metrics <- function(true, prob, th = 0.5) {
  true <- factor(true, levels = c("No","Yes"))
  pred <- factor(ifelse(prob >= th, "Yes", "No"), levels = c("No","Yes"))
  cm <- caret::confusionMatrix(pred, true, positive = "Yes")
  tibble::tibble(
    Accuracy  = unname(cm$overall["Accuracy"]),
    Precision = yardstick::precision_vec(truth = true, estimate = pred,
                                         estimator = "binary", event_level = "second"),
    Recall    = yardstick::recall_vec(truth = true, estimate = pred,
                                      estimator = "binary", event_level = "second"),
    F1        = yardstick::f_meas_vec(truth = true, estimate = pred, beta = 1,
                                      estimator = "binary", event_level = "second"),
    MCC       = yardstick::mcc_vec(truth = true, estimate = pred,
                                   estimator = "binary", event_level = "second")
  )
}
point_on_roc <- function(prob, y, th) {
  y <- factor(y, levels = c("No","Yes"))
  pred <- ifelse(prob >= th, "Yes", "No")
  tp <- sum(pred == "Yes" & y == "Yes")
  fn <- sum(pred == "No"  & y == "Yes")
  fp <- sum(pred == "Yes" & y == "No")
  tn <- sum(pred == "No"  & y == "No")
  tpr <- if ((tp + fn) > 0) tp/(tp+fn) else 0
  fpr <- if ((fp + tn) > 0) fp/(fp+tn) else 0
  data.frame(FPR = fpr, TPR = tpr)
}
point_on_pr <- function(prob, y, th) {
  y <- factor(y, levels = c("No","Yes"))
  pred <- ifelse(prob >= th, "Yes", "No")
  tp <- sum(pred == "Yes" & y == "Yes")
  fp <- sum(pred == "Yes" & y == "No")
  fn <- sum(pred == "No"  & y == "Yes")
  precision <- if ((tp + fp) > 0) tp/(tp+fp) else 0
  recall    <- if ((tp + fn) > 0) tp/(tp+fn) else 0
  data.frame(Recall = recall, Precision = precision)
}

# ---- PREDICTION TAB: load models bundle + helpers ----
bundle <- safe_read("artifacts/models_bundle.rds")
have_bundle <- !is.null(bundle)

get_pos_prob <- function(p, positive = "Yes") {
  if (is.vector(p)) as.numeric(p)
  else if (is.matrix(p)) {
    if (!is.null(colnames(p)) && positive %in% colnames(p)) as.numeric(p[,positive, drop = TRUE])
    else as.numeric(p[,2, drop = TRUE])
  } else stop("Unknown prediction object type.")
}
align_xgb <- function(new_df, wanted_cols) {
  mm <- model.matrix(~ . - 1, data = new_df)
  mm <- as.data.frame(mm)
  missing <- setdiff(wanted_cols, colnames(mm))
  for (m in missing) mm[[m]] <- 0
  mm <- mm[, wanted_cols, drop = FALSE]
  as.matrix(mm)
}
scale_for_knn <- function(df, numeric_cols, minmax) {
  out <- df
  for (nm in numeric_cols) {
    mm <- minmax[[nm]]
    out[[nm]] <- (out[[nm]] - mm["min"]) / (mm["max"] - mm["min"] + 1e-9)
  }
  out
}

# ---- UI ----
ui <- fluidPage(
  theme = shinythemes::shinytheme("flatly"),
  titlePanel("CardioVascular Disease Risk Prediction — Framingham Heart Disease Dataset Machine Learning Dashboard"),
  # Author banner
  tags$div(
    style = "padding:6px; background:#f7fbff; border:1px solid #d7e9ff; border-radius:8px; margin-bottom:8px; font-size:90%;",
    HTML('
      <div><b>By Dr. Frederick Vaz</b>, Community Medicine, Goa Medical College</div>
      <div>
        Connect with Dr. Frederick Vaz:
        <a href="mailto:frederickvaz@rediffmail.com" target="_blank">frederickvaz@rediffmail.com</a> |
        <a href="https://www.linkedin.com/in/frederick-vaz-8368101b4" target="_blank">LinkedIn</a> |
        <a href="https://www.researchgate.net/profile/Frederick-Vaz" target="_blank">ResearchGate</a>
      </div>
    ')
  ),
  shinyWidgets::prettySwitch("interactiveROC", "Interactive ROC (Plotly)?", value = TRUE),
  
  tabsetPanel(id = "tabs", type = "tabs",
              # ---- Overview ----
              tabPanel("Overview",
                       br(),
                       h4("AUC & Metrics @ 0.5"),
                       tableOutput("auc_table"),
                       br(),
                       h4("ROC — All Models"),
                       conditionalPanel("input.interactiveROC == true",
                                        plotlyOutput("roc_all_plotly", height = "480px")
                       ),
                       conditionalPanel("input.interactiveROC == false",
                                        plotOutput("roc_all_static", height = "480px")
                       ),
                       br(),
                       h4("Confusion Matrices @ 0.5"),
                       plotOutput("conf_all", height = "600px")
              ),
              
              # ---- Stacked Thresholds ----
              tabPanel("Stacked Thresholds",
                       fluidRow(
                         column(
                           width = 4,
                           radioButtons(
                             "stack_th_choice", "Choose threshold for Stacked model:",
                             choices = c("0.5" = "fixed", "Youden" = "youden", "F1" = "f1"),
                             selected = "youden"
                           ),
                           verbatimTextOutput("stack_th_value"),
                           br(),
                           h4("Stacked Metrics @ Threshold"),
                           tableOutput("stack_metrics")
                         ),
                         column(
                           width = 8,
                           h4("ROC with Threshold Markers"),
                           plotOutput("roc_stacked", height = "320px"),
                           h4("PR with Threshold Markers"),
                           plotOutput("pr_stacked", height = "320px")
                         )
                       ),
                       hr(),
                       h4("F1 vs Threshold (Stacked)"),
                       plotOutput("f1_curve_plot", height = "280px")
              ),
              
              # ---- ROC/PR Explorer ----
              tabPanel("ROC / PR Explorer",
                       fluidRow(
                         column(
                           width = 4,
                           selectInput("which_model", "Model", choices = names(model_probs), selected = "Stacked"),
                           radioButtons(
                             "which_th", "Threshold",
                             choices = c("0.5" = "fixed", "Youden (per model)" = "youden", "F1 (per model)" = "f1"),
                             selected = "fixed"
                           ),
                           helpText("If per-model thresholds were saved, they will be used; otherwise 0.5.")
                         ),
                         column(
                           width = 8,
                           h4("ROC (selected model)"),
                           plotOutput("roc_model", height = "320px"),
                           h4("PR (selected model)"),
                           plotOutput("pr_model", height = "320px"),
                           h4("Metrics @ Threshold"),
                           tableOutput("metrics_model")
                         )
                       )
              ),
              
              # ---- EDA ----
              tabPanel("EDA",
                       fluidRow(
                         column(6,
                                h4("Continuous Predictors (histograms)"),
                                if (is.null(hist_continuous)) div("No EDA histogram artifact found.")
                                else plotOutput("eda_hist", height = "520px")
                         ),
                         column(6,
                                h4("Categorical Predictors (bar charts)"),
                                if (is.null(bar_categorical)) div("No EDA bar-chart artifact found.")
                                else plotOutput("eda_bar", height = "520px")
                         )
                       )
              ),
              
              # ---- SHAP ----
              tabPanel("SHAP",
                       fluidRow(
                         column(6,
                                h4("XGBoost: Mean |SHAP|"),
                                if (is.null(shap_xgb_bar)) div("No XGBoost SHAP artifact found.")
                                else plotOutput("shap_xgb", height = "500px")
                         ),
                         column(6,
                                h4("Random Forest: Mean |SHAP|"),
                                if (is.null(shap_rf_bar)) div("No RF SHAP artifact found.")
                                else plotOutput("shap_rf", height = "500px")
                         )
                       )
              ),
              
              # ---- Data ----
              tabPanel("Data",
                       h4("Test Set (first 50 rows)"),
                       DTOutput("data_table")
              ),
              
              # ---- About (from abstract) ----
              tabPanel("About",
                       br(),
                       h3("Background"),
                       p("The Framingham Heart Study remains a Landmark study in cardiovascular disease epidemiology, It enabled identification of key CVD risk factors. Advances in machine learning (ML) now provide new opportunities to enhance CVD risk prediction by leveraging ML approaches and interactive decision-support tools."),
                       h3("Objectives"),
                       p("To develop an end-to-end ML pipeline using R programming by encompassing data preprocessing, model training, evaluation, and deployment using the Framingham Heart Study dataset, and to integrate the results into an interactive dashboard and a clinician facing, patient-level prediction app."),
                       h3("Methodology"),
                       p("Nine base ML models (Logistic Regression, Random Forest, Decision Tree, XGBoost, Support Vector Machine, Neural Network, k-Nearest Neighbors, AdaBoost, and Naïve Bayes) were trained on a cleaned Framingham dataset. Models were evaluated on an independent test set using AUC, accuracy, precision, recall, F1-score, and Matthews Correlation Coefficient (MCC). A meta-learner stacked model combined base-model outputs. ROC curves, confusion matrices, EDA visualizations and SHAP feature importance were embedded into a Shiny dashboard with a clinician-facing prediction app."),
                       h3("Implications"),
                       p("This work demonstrates a reproducible, end-to-end R pipeline for CVD risk prediction with direct deployment into an interactive dashboard and point-of-care prediction tool. The approach is generalizable to other clinical prediction problems, enabling rapid translation from model development to clinical application.")
              ),
              
              # ---- Predict (Stacked Model) — HDL/LDL removed (styled clinical context; no interpretation guide) ----
              tabPanel("Prediction App",
                       if (!have_bundle) {
                         tags$div(
                           style = "margin:20px; padding:12px; border:1px solid #f5c2c7; background:#f8d7da; border-radius:8px;",
                           HTML("<b>models_bundle.rds not found.</b><br/>Please re-run model_training.R to create <code>artifacts/models_bundle.rds</code>.")
                         )
                       } else {
                         fluidRow(
                           column(
                             width = 4,
                             h4("Enter patient details"),
                             helpText("This tool estimates Probability of CVD in the patient from an ML stacked model trained on the Framingham Heart Disease dataset."),
                             numericInput("AGE",       "Age (years)",               50, 20, 100, 1),
                             selectInput("SEX",        "Sex",                       choices = c("Male" = 1, "Female" = 2), selected = 1),
                             numericInput("TOTCHOL",   "Total Cholesterol (mg/dL)", 220, 80, 500, 1),
                             numericInput("SYSBP",     "Systolic BP (mmHg)",        130, 70, 260, 1),
                             numericInput("DIABP",     "Diastolic BP (mmHg)",        80, 40, 140, 1),
                             numericInput("BMI",       "BMI (kg/m^2)",               27, 10, 60,  0.1),
                             numericInput("HEARTRTE",  "Heart Rate (bpm)",           72, 30, 200, 1),
                             numericInput("GLUCOSE",   "Glucose (mg/dL)",            95, 40, 400, 1),
                             numericInput("CIGPDAY",   "Cigarettes / day",            0,  0,  60,  1),
                             selectInput("PREVHYP",    "Hypertensive?",             choices = c("No" = 0, "Yes" = 1), selected = 0),
                             selectInput("BPMEDS",     "On Anti-Hypertensives?",    choices = c("No" = 0, "Yes" = 1), selected = 0),
                             selectInput("CURSMOKE",   "Current smoker?",           choices = c("No" = 0, "Yes" = 1), selected = 0),
                             selectInput("DIABETES",   "Diabetes?",                 choices = c("No" = 0, "Yes" = 1), selected = 0),
                             hr(),
                             radioButtons("pred_threshold", "Classification Threshold",
                                          choices = c("0.5 (default)" = "fixed",
                                                      "Youden (stacked)" = "youden",
                                                      "Best F1 (stacked)" = "f1"),
                                          selected = "youden"
                             ),
                             actionButton("predict", "Predict Risk", class = "btn btn-primary")
                           ),
                           column(
                             width = 8,
                             h4("Prediction"),
                             
                             # Prominent, color-coded summary box
                             uiOutput("stacked_summary"),
                             
                             # Clinical note (now includes your interpretation-guide text)
                             tags$div(
                               style = "margin-top:10px; background:#eaf2ff; border:1px solid #c9dcff; border-radius:8px; padding:12px; font-size:1.05em;",
                               HTML("<b>Clinical note:</b> The model provides an estimated probability of future cardiovascular disease (CVD) events based on the entered risk factor profile. The “At Risk: YES/NO” classification is derived by applying the selected probability threshold (cut‑off). This prediction is not a diagnosis and should not be used in isolation for clinical decision‑making. Management decisions should be guided by established cardiovascular risk assessment guidelines, comprehensive clinical evaluation, and patient preferences. Threshold strategies such as Youden or best F1 balance sensitivity and specificity differently; choose a cut‑off consistent with your clinical context.")
                             ),
                             
                             plotOutput("bar_models", height = "260px"),
                             tableOutput("probs_table")
                           )
                         )
                       }
              )
  )
)

# ---- Server ----
server <- function(input, output, session){
  # Overview
  output$auc_table <- renderTable({
    if (is.null(auc_table_df)) return(data.frame(Note = "auc_table_df.rds not found"))
    auc_table_df
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$roc_all_static <- renderPlot({
    if (is.null(roc_ggplot)) {
      plot.new(); title("roc_ggplot.rds not found")
    } else {
      roc_ggplot
    }
  })
  output$roc_all_plotly <- renderPlotly({
    if (is.null(roc_ggplot)) return(NULL)
    plotly::ggplotly(roc_ggplot)
  })
  output$conf_all <- renderPlot({
    if (is.null(conf_plot)) {
      plot.new(); title("conf_plot.rds not found")
    } else {
      conf_plot
    }
  })
  
  # Stacked thresholds
  stack_th <- reactive({
    switch(input$stack_th_choice,
           "fixed"  = 0.5,
           "youden" = stack_th_youden,
           "f1"     = stack_th_f1,
           0.5
    )
  })
  output$stack_th_value <- renderText({
    paste("Threshold =", round(stack_th(), 4))
  })
  output$stack_metrics <- renderTable({
    compute_metrics(test$CVD, prob_stacked, th = stack_th()) |>
      dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3)))
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$roc_stacked <- renderPlot({
    r <- auc_list$Stacked$roc
    df <- data.frame(FPR = rev(1 - r$specificities), TPR = rev(r$sensitivities))
    pt_y <- point_on_roc(prob_stacked, test$CVD, stack_th_youden)
    pt_f <- point_on_roc(prob_stacked, test$CVD, stack_th_f1)
    ggplot(df, aes(FPR, TPR)) +
      geom_line(linewidth = 1.1, color = "#2C3E50") +
      geom_abline(linetype = "dashed", color = "gray60") +
      geom_point(data = pt_y, aes(FPR, TPR), shape = 21, size = 3, fill = "#E67E22") +
      geom_point(data = pt_f, aes(FPR, TPR), shape = 21, size = 3, fill = "#18BC9C") +
      labs(title = "Stacked ROC with Youden (orange) & F1 (green)",
           x = "False Positive Rate (1 - Specificity)", y = "Sensitivity") +
      theme_minimal(base_size = 13)
  })
  output$pr_stacked <- renderPlot({
    scores <- as.numeric(prob_stacked)
    labels <- ifelse(test$CVD == "Yes", 1, 0)
    pr <- PRROC::pr.curve(scores.class0 = scores, weights.class0 = labels, curve = TRUE)
    pr_df <- data.frame(Recall = pr$curve[,1], Precision = pr$curve[,2])
    pt_y <- point_on_pr(prob_stacked, test$CVD, stack_th_youden)
    pt_f <- point_on_pr(prob_stacked, test$CVD, stack_th_f1)
    ggplot(pr_df, aes(Recall, Precision)) +
      geom_line(linewidth = 1.1, color = "#2C3E50") +
      geom_point(data = pt_y, aes(Recall, Precision), shape = 21, size = 3, fill = "#E67E22") +
      geom_point(data = pt_f, aes(Recall, Precision), shape = 21, size = 3, fill = "#18BC9C") +
      labs(title = "Stacked PR with Youden (orange) & F1 (green)",
           x = "Recall", y = "Precision") +
      theme_minimal(base_size = 13)
  })
  output$f1_curve_plot <- renderPlot({
    if (nrow(f1_curve_df) == 0) {
      plot.new(); title("No F1 curve artifact found.")
    } else {
      ggplot(f1_curve_df, aes(threshold, f1)) +
        geom_line(linewidth = 1.1) +
        geom_vline(xintercept = stack_th_f1, linetype = "dashed", color = "red") +
        labs(x = "Threshold", y = "F1", title = "F1 vs Threshold (Stacked)") +
        theme_minimal()
    }
  })
  
  # Explorer
  per_model_threshold <- reactive({
    m <- input$which_model
    req(m)
    th_fixed <- 0.5
    if (is.null(thr_art) || is.null(thr_art$per_model)) {
      return(list(fixed = th_fixed, youden = th_fixed, f1 = th_fixed))
    }
    pm <- thr_art$per_model[[m]]
    if (is.null(pm)) return(list(fixed = th_fixed, youden = th_fixed, f1 = th_fixed))
    list(
      fixed  = th_fixed,
      youden = if (!is.null(pm$youden)) as.numeric(pm$youden) else th_fixed,
      f1     = if (!is.null(pm$f1))     as.numeric(pm$f1)     else th_fixed
    )
  })
  current_prob <- reactive({ model_probs[[input$which_model]] })
  current_th <- reactive({
    ths <- per_model_threshold()
    switch(input$which_th,
           "fixed"  = ths$fixed,
           "youden" = ths$youden,
           "f1"     = ths$f1,
           0.5
    )
  })
  output$roc_model <- renderPlot({
    pr <- current_prob(); req(pr)
    r  <- pROC::roc(test$CVD, pr)
    df <- data.frame(FPR = rev(1 - r$specificities), TPR = rev(r$sensitivities))
    pt <- point_on_roc(pr, test$CVD, current_th())
    ggplot(df, aes(FPR, TPR)) +
      geom_line(linewidth = 1.1, color = "#2C3E50") +
      geom_abline(linetype = "dashed", color = "gray60") +
      geom_point(data = pt, aes(FPR, TPR), shape = 21, size = 3, fill = "#2E86C1") +
      labs(title = paste("ROC —", input$which_model),
           x = "False Positive Rate (1 - Specificity)", y = "Sensitivity") +
      theme_minimal(base_size = 13)
  })
  output$pr_model <- renderPlot({
    pr <- current_prob(); req(pr)
    labels <- ifelse(test$CVD == "Yes", 1, 0)
    prc <- PRROC::pr.curve(scores.class0 = as.numeric(pr), weights.class0 = labels, curve = TRUE)
    df <- data.frame(Recall = prc$curve[,1], Precision = prc$curve[,2])
    pt <- point_on_pr(pr, test$CVD, current_th())
    ggplot(df, aes(Recall, Precision)) +
      geom_line(linewidth = 1.1, color = "#2C3E50") +
      geom_point(data = pt, aes(Recall, Precision), shape = 21, size = 3, fill = "#2E86C1") +
      labs(title = paste("PR —", input$which_model),
           x = "Recall", y = "Precision") +
      theme_minimal(base_size = 13)
  })
  output$metrics_model <- renderTable({
    pr <- current_prob(); req(pr)
    compute_metrics(test$CVD, pr, th = current_th()) |>
      dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3)))
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  # EDA + SHAP + Data
  output$eda_hist <- renderPlot({ hist_continuous })
  output$eda_bar  <- renderPlot({ bar_categorical })
  output$shap_xgb <- renderPlot({ shap_xgb_bar })
  output$shap_rf  <- renderPlot({ shap_rf_bar })
  output$data_table <- renderDT({
    DT::datatable(raw_test, extensions = "Buttons",
                  options = list(scrollX = TRUE, pageLength = 10, dom = "Bfrtip", buttons = c("copy","csv","excel"))
    )
  })
  
  # ---- Predict tab logic (have bundle) ----
  if (have_bundle) {
    # Bundle objects (should now reflect HDL/LDL removal)
    risk_vars    <- bundle$risk_vars
    numeric_cols <- bundle$numeric_cols
    xgb_cols     <- bundle$xgb_cols
    minmax       <- bundle$minmax
    knn_train_x  <- bundle$knn_train_x
    knn_train_y  <- bundle$knn_train_y
    th_youden    <- bundle$th_youden
    th_f1        <- bundle$th_f1
    
    # Build input row WITHOUT HDLC/LDLC
    new_row <- reactive({
      data.frame(
        AGE      = as.numeric(input$AGE),
        SEX      = as.numeric(input$SEX),       # 1=Male, 2=Female
        TOTCHOL  = as.numeric(input$TOTCHOL),
        SYSBP    = as.numeric(input$SYSBP),
        DIABP    = as.numeric(input$DIABP),
        BMI      = as.numeric(input$BMI),
        HEARTRTE = as.numeric(input$HEARTRTE),
        GLUCOSE  = as.numeric(input$GLUCOSE),
        CIGPDAY  = as.numeric(input$CIGPDAY),
        PREVHYP  = as.numeric(input$PREVHYP),   # 0/1
        BPMEDS   = as.numeric(input$BPMEDS),    # 0/1
        CURSMOKE = as.numeric(input$CURSMOKE),  # 0/1
        DIABETES = as.numeric(input$DIABETES)   # 0/1
      )
    })
    
    all_probs <- eventReactive(input$predict, {
      nr <- new_row()
      m_logit <- bundle$model_logit
      m_rf    <- bundle$model_rf
      m_tree  <- bundle$model_tree
      m_xgb   <- bundle$model_xgb
      m_svm   <- bundle$model_svm
      m_nn    <- bundle$model_nn
      m_ada   <- bundle$model_ada
      m_nb    <- bundle$model_nb
      meta    <- bundle$meta_fit
      
      p_logit <- as.numeric(predict(m_logit, nr, type = "response"))
      p_rf    <- as.numeric(predict(m_rf, nr, type = "prob")[,"Yes"])
      p_tree  <- as.numeric(predict(m_tree, nr, type = "prob")[,"Yes"])
      mm      <- align_xgb(nr, xgb_cols)
      p_xgb   <- as.numeric(predict(m_xgb, newdata = mm))
      p_svm   <- as.numeric(attr(predict(m_svm, nr, probability = TRUE), "probabilities")[,"Yes"])
      p_nn    <- as.numeric(predict(m_nn, nr, type = "raw"))
      
      nr_scaled <- scale_for_knn(nr, numeric_cols, minmax)
      pred_knn  <- class::knn(
        train = knn_train_x[, colnames(knn_train_x) != "CVD", drop = FALSE],
        test  = nr_scaled[,  colnames(knn_train_x) != "CVD", drop = FALSE],
        cl    = knn_train_y, k = 5, prob = TRUE
      )
      p_knn <- ifelse(pred_knn == "Yes", attr(pred_knn, "prob"), 1 - attr(pred_knn, "prob"))
      p_knn <- as.numeric(p_knn)
      
      p_ada <- as.numeric(get_pos_prob(predict(m_ada, nr, type = "prob"), "Yes"))
      p_nb  <- as.numeric(predict(m_nb, nr, type = "raw")[,"Yes"])
      
      meta_new <- data.frame(
        logit = p_logit, rf = p_rf, tree = p_tree, xgb = p_xgb,
        svm = p_svm, nn = p_nn, knn = p_knn, ada = p_ada, nb = p_nb
      )
      p_stack <- as.numeric(predict(meta, meta_new, type = "response"))
      
      list(
        base = c(Logistic=p_logit, RandomForest=p_rf, DecisionTree=p_tree, XGBoost=p_xgb,
                 SVM=p_svm, NeuralNet=p_nn, kNN=p_knn, AdaBoost=p_ada, NaiveBayes=p_nb),
        stacked = p_stack
      )
    })
    
    # Prominent, color-coded summary box (percentage + threshold + class)
    output$stacked_summary <- renderUI({
      req(all_probs())
      p  <- all_probs()$stacked
      th <- switch(input$pred_threshold, fixed = 0.5, youden = th_youden, f1 = th_f1, 0.5)
      pred_class <- ifelse(p >= th, "Yes", "No")
      
      # vivid scheme: green for No, red for Yes
      bg  <- if (pred_class == "Yes") "#ffe6e6" else "#e8f6e8"
      txt <- if (pred_class == "Yes") "#8b0000" else "#0b6b0b"
      brd <- if (pred_class == "Yes") "#ffb3b3" else "#a8e0a8"
      
      prob_pct <- sprintf('%.1f%%', p*100)
      
      HTML(sprintf(
        "<div style='background:%s; color:%s; border:2px solid %s; border-radius:10px;
                     padding:16px 18px; font-size:1.35em; font-weight:700; line-height:1.3;'>
           <div>Estimated probability of CVD: %s</div>
           <div>Threshold selected: %.2f</div>
           <div>Patient Classified as At Risk of CVD at above threshold?: %s</div>
         </div>",
        bg, txt, brd, prob_pct, th, pred_class
      ))
    })
    
    output$bar_models <- renderPlot({
      req(all_probs())
      bp <- all_probs()$base
      df <- data.frame(Model = names(bp), Probability = as.numeric(bp))
      ggplot(df, aes(x = reorder(Model, Probability), y = Probability)) +
        geom_col(fill = "#2E86C1") +
        coord_flip() +
        ylim(0, 1) +
        labs(title = "Base Models — P(Yes)", x = NULL, y = "Probability") +
        theme_minimal(base_size = 12)
    })
    output$probs_table <- renderTable({
      req(all_probs())
      cbind(
        t(round(all_probs()$base, 3)),
        Stacked = round(all_probs()$stacked, 3)
      )
    }, rownames = FALSE)
  }
}

shinyApp(ui, server)
