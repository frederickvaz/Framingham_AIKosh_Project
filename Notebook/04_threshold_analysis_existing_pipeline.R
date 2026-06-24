
##This is Part 2 of the Study
##The base as well as stacked models are underperforming
##Threshold analysis is done 

# threshold_analysis.R
set.seed(42)
library(tidyverse); library(pROC); library(PRROC); library(caret)

art <- readRDS("artifacts/model_outputs.rds")
test <- art$test
p_stack <- art$prob_stacked

# --- Youden ---
roc_obj <- pROC::roc(test$CVD, p_stack, levels = c("No","Yes"))
youden <- pROC::coords(roc_obj, "best", ret = c("threshold","sensitivity","specificity","youden"),
                       best.method = "youden")
th_youden <- as.numeric(youden["threshold"])

# --- Best F1 (safe) ---
f1_safe <- function(truth, prob, th){
  pred <- factor(ifelse(prob >= th, "Yes","No"), levels=c("No","Yes"))
  tp <- sum(pred=="Yes" & truth=="Yes"); fp <- sum(pred=="Yes" & truth=="No")
  fn <- sum(pred=="No"  & truth=="Yes")
  precision <- if ((tp+fp)==0) 0 else tp/(tp+fp)
  recall    <- if ((tp+fn)==0) 0 else tp/(tp+fn)
  if ((precision+recall)==0) 0 else 2*precision*recall/(precision+recall)
}
thr <- seq(0,1,by=0.01)
f1s <- sapply(thr, function(t) f1_safe(test$CVD, p_stack, t))
th_f1 <- thr[which.max(f1s)]

# --- Metrics @ thresholds ---
metrics_at <- function(th){
  pred <- factor(ifelse(p_stack >= th, "Yes","No"), levels=c("No","Yes"))
  cm <- caret::confusionMatrix(pred, test$CVD, positive="Yes")
  tibble(
    Threshold = th,
    Accuracy  = as.numeric(cm$overall["Accuracy"]),
    Sensitivity = as.numeric(cm$byClass["Sensitivity"]),
    Specificity = as.numeric(cm$byClass["Specificity"]),
    Precision   = as.numeric(cm$byClass["Pos Pred Value"]),
    Recall      = as.numeric(cm$byClass["Sensitivity"]),
    F1          = if ((cm$byClass["Pos Pred Value"] + cm$byClass["Sensitivity"])==0) 0 else
      2*cm$byClass["Pos Pred Value"]*cm$byClass["Sensitivity"]/(cm$byClass["Pos Pred Value"]+cm$byClass["Sensitivity"]),
    Balanced_Acc = as.numeric(cm$byClass["Balanced Accuracy"])
  )
}
metrics_tbl <- bind_rows(
  metrics_at(th_youden) %>% mutate(Method="Youden"),
  metrics_at(th_f1)     %>% mutate(Method="Best F1")
)

# --- Plots with markers ---
# Option A (quiet): drop size= to avoid the ggplot2 warning bubbling via ggroc
roc_plot_stacked <- ggroc(roc_obj, color = "blue") +
  geom_vline(xintercept = 1 - metrics_tbl$Specificity[metrics_tbl$Method=="Youden"],
             linetype = "dashed", color = "red") +
  geom_vline(xintercept = 1 - metrics_tbl$Specificity[metrics_tbl$Method=="Best F1"],
             linetype = "dashed", color = "darkgreen") +
  labs(title = "Stacked: ROC with Thresholds",
       x = "1 - Specificity", y = "Sensitivity") +
  theme_minimal()

roc_plot_stacked
# Precision-Recall plot
pr_obj <- PRROC::pr.curve(scores.class0 = p_stack[test$CVD=="Yes"],
                          scores.class1 = p_stack[test$CVD=="No"], curve = TRUE)
pr_df <- data.frame(Recall = pr_obj$curve[,1], Precision = pr_obj$curve[,2])

# Use linewidth here (ggplot2 ≥ 3.4)
pr_plot_stacked <- ggplot(pr_df, aes(Recall, Precision)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_vline(xintercept = metrics_tbl$Recall[metrics_tbl$Method=="Youden"],
             linetype = "dashed", color = "red") +
  geom_vline(xintercept = metrics_tbl$Recall[metrics_tbl$Method=="Best F1"],
             linetype = "dashed", color = "darkgreen") +
  labs(title = "Stacked: Precision–Recall with Thresholds") +
  theme_minimal()

pr_plot_stacked
# --- Save artifacts for the app ---
f1_curve <- data.frame(threshold = thr, f1 = f1s)

saveRDS(list(
  th_youden = th_youden,
  th_f1     = th_f1,
  metrics_tbl = metrics_tbl,
  roc_plot_stacked = roc_plot_stacked,
  pr_plot_stacked  = pr_plot_stacked,
  f1_curve = f1_curve
), "artifacts/threshold_artifacts.rds")

ggsave("figures/stacked_ROC_thresholds.png", roc_plot_stacked, width = 7, height = 5, dpi = 300)
ggsave("figures/stacked_PR_thresholds.png",  pr_plot_stacked,  width = 7, height = 5, dpi = 300)
message("Saved thresholds and plots in ./artifacts and ./figures")

