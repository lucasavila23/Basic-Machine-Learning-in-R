# models/10_compare_models.R - Compare all the models and choose the final one
# Run after the model files, from the 10_Final_Project folder
# Saves model_results.xlsx (all the metrics) and the graphs graphs/Modeling/10_*
#
# How we choose (Sessions 14-16): we never used the test set for tuning, so it shows how the models
# work with new applicants. We choose by AUC because it does not depend on the threshold and it works
# with our 69/31 classes. We also look at sensitivity, because a bad applicant we miss (who does not pay)
# costs the bank more than a good applicant we reject

library(writexl)
library(caret)
library(pROC)
source("00_Graph_theme.R")

slugs = c("decision_tree", "random_forest", "adaboost", "knn", "logistic_regression",
          "boosted_logistic", "linear_svm", "svm_radial", "svm_polynomial", "neural_network")
metrics = do.call(rbind, lapply(slugs, function(s) read.csv(file.path("results", paste0(s, "_metrics.csv")))))
folds = do.call(rbind, lapply(slugs, function(s) read.csv(file.path("results", paste0(s, "_cv_folds.csv")))))
probs = do.call(rbind, lapply(slugs, function(s) read.csv(file.path("results", paste0(s, "_test_probs.csv")))))
probs$truth = factor(probs$truth, levels = c("bad", "good"))

metrics = metrics[order(-metrics$Test_AUC), ]
print(metrics)
write_xlsx(list(Metrics = metrics, CV_folds = folds), "model_results.xlsx")

# 10 models are too many colours, so the best model (highest test AUC) is dark blue and the rest grey
model_colors = setNames(ifelse(metrics$Model == metrics$Model[1], "#006BA2", "#9fb4c0"), metrics$Model)

#graph: cross validation results (10 folds, train set)----
cv_long = data.frame(Model = rep(folds$Model, 3),
                     Metric = rep(c("AUC", "Sensitivity (bad caught)", "Specificity (good kept)"), each = nrow(folds)),
                     Value = c(folds$ROC, folds$Sens, folds$Spec))
cv_long$Model = factor(cv_long$Model, levels = rev(metrics$Model))
cv_long$Metric = factor(cv_long$Metric, levels = c("AUC", "Sensitivity (bad caught)", "Specificity (good kept)"))

p = ggplot(cv_long, aes(x = Model, y = Value, fill = Model)) +
  geom_boxplot(width = 0.6, outlier.size = 1) +
  coord_flip() +
  facet_wrap(~ Metric, scales = "free_x") +
  scale_fill_manual(values = model_colors) +
  labs(title = "Cross validation results of the tuned models",
       subtitle = "Spread over the 10 folds of the training set; sorted by test AUC; dark blue = best test AUC",
       x = NULL, y = "Value") +
  theme_project() + theme(legend.position = "none", panel.spacing = unit(1.5, "lines"))
print(p)
save_graph(p, "Modeling", "10_compare_cv_auc_sensitivity_specificity", width = 11, height = 5.5)

#graph: test-set metrics----
metric_cols = c(Accuracy = "Test_Accuracy", Sensitivity = "Test_Sensitivity", Specificity = "Test_Specificity",
                Precision = "Test_Precision", F1 = "Test_F1", AUC = "Test_AUC")
test_long = data.frame(Model = rep(metrics$Model, length(metric_cols)),
                       Metric = factor(rep(names(metric_cols), each = nrow(metrics)), levels = names(metric_cols)),
                       Value = unlist(metrics[, metric_cols], use.names = FALSE))
test_long$Model = factor(test_long$Model, levels = rev(metrics$Model))

p = ggplot(test_long, aes(x = Model, y = Value, fill = Model)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", Value)), hjust = -0.15, size = 3, fontface = "bold") +
  coord_flip() +
  facet_wrap(~ Metric, ncol = 3) +
  scale_y_continuous(limits = c(0, 1.12), breaks = seq(0, 1, 0.25), expand = expansion(mult = c(0, 0))) +
  scale_fill_manual(values = model_colors) +
  labs(title = "Test-set performance of the ten models",
       subtitle = "Sorted by AUC; dark blue = best test AUC; positive class = bad; threshold 0.5",
       x = NULL, y = "Value (0 to 1)") +
  theme_project() + theme(legend.position = "none", panel.spacing = unit(1.5, "lines"))
print(p)
save_graph(p, "Modeling", "10_compare_test_metrics", width = 11, height = 8)

#graph: ROC curves of all models on the test set----
roc_labels = setNames(sprintf("%s (AUC %.2f)", metrics$Model, metrics$Test_AUC), metrics$Model)
roc_long = do.call(rbind, lapply(metrics$Model, function(m) {
  d = probs[probs$Model == m, ]
  r = roc(d$truth, d$prob_bad, levels = c("good", "bad"), direction = "<")
  data.frame(Model = roc_labels[[m]], FPR = 1 - r$specificities, TPR = r$sensitivities)
}))
roc_long$Model = factor(roc_long$Model, levels = roc_labels)

p = ggplot(roc_long, aes(x = FPR, y = TPR)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
  geom_step(aes(colour = Model == roc_labels[1]), linewidth = 0.9, direction = "vh") +
  scale_colour_manual(values = c(`TRUE` = "#006BA2", `FALSE` = "#5f7d8c"), guide = "none") +
  facet_wrap(~ Model, ncol = 5) +
  coord_equal() +
  scale_x_continuous(breaks = c(0, 0.5, 1)) + scale_y_continuous(breaks = c(0, 0.5, 1)) +
  labs(title = "ROC curves on the test set",
       subtitle = "One panel per model, sorted by AUC; dashed line = random guessing (AUC 0.5)",
       x = "False positive rate (1 - specificity)", y = "True positive rate (sensitivity)") +
  theme_project() + theme(panel.spacing = unit(1.2, "lines"))
print(p)
save_graph(p, "Modeling", "10_compare_roc_curves", width = 13, height = 7)

#graph: lift chart of the top 3 models (Session 16)----
# % of applicants the bank has to check (most risky first) to find 80% of the bad ones
top3 = metrics$Model[1:3]
lift_data = data.frame(credit_risk = probs$truth[probs$Model == top3[1]],
                       sapply(top3, function(m) probs$prob_bad[probs$Model == m]))
names(lift_data)[-1] = make.names(top3)
lift_obj = lift(as.formula(paste("credit_risk ~", paste(make.names(top3), collapse = " + "))),
                data = lift_data, class = "bad")
print(lift_obj, values = 80)
p = ggplot(lift_obj, values = 80) +
  scale_colour_manual(NULL, values = c("#006BA2", "#EBB434", "#379A8B"), labels = top3) +
  labs(title = "Lift chart: top 3 models by AUC",
       subtitle = "Applicants checked (highest predicted risk first) vs bad applicants found; reference line at 80%",
       x = "% of applicants checked", y = "% of bad applicants found") +
  theme_project()
print(p)
save_graph(p, "Modeling", "10_compare_lift_top3")

#graph: time to train (tuning with cross validation) and to predict the test set----
time_long = data.frame(Model = rep(metrics$Model, 2),
                       Step = rep(c("Training (10-fold cross validation + final model)", "Testing (predict 284 applicants)"),
                                  each = nrow(metrics)),
                       Seconds = c(metrics$Train_seconds, metrics$Test_seconds))
time_long$Step = factor(time_long$Step, levels = unique(time_long$Step))
time_long$Model = factor(time_long$Model, levels = metrics$Model[order(metrics$Train_seconds)])
p = ggplot(time_long, aes(x = Model, y = Seconds)) +
  geom_col(width = 0.7, fill = "#006BA2") +
  geom_text(aes(label = sprintf("%.2f s", Seconds)), hjust = -0.15, size = 3) +
  coord_flip() +
  facet_wrap(~ Step, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "How long each model takes",
       subtitle = "Seconds on one laptop; the more values we tune, the longer the training",
       x = NULL, y = "Seconds") +
  theme_project() + theme(panel.spacing = unit(1.5, "lines"))
print(p)
save_graph(p, "Modeling", "10_compare_time", width = 11)

#final model----
best = metrics[1, ]
print(best)
cat("Final model (highest test AUC):", best$Model, "with", best$Best_parameters, "\n")
