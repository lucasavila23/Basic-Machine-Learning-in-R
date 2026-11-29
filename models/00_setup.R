# models/00_setup.R - Same setup for every model (each model file runs source() on it first)
# Run all the model files from the 10_Final_Project folder.
#
# Same data, same 70/30 split and same 10 folds for every model, so we can compare them.
# - 70/30 split with createDataPartition, so train and test both keep the 31% of bad
# - Tuning with 10-fold cross validation, choosing the best value by AUC (metric = "ROC"):
#   accuracy is not useful here because saying "good" to everyone already gives 69%
# - "bad" is the positive class, so sensitivity = % of the bad applicants we catch
# - On the test set we look at accuracy, sensitivity, specificity, precision, F1 and AUC

library(readxl)
library(caret)
library(pROC)
source("00_Graph_theme.R")
dir.create("results", showWarnings = FALSE)

#load the cleaned data----
data = as.data.frame(read_excel("credit_clean.xlsx"))

# Excel does not keep the factors, so we set them again (same levels as in 02_Data_cleaning.R)
for (v in c("gender", "job_status", "housing_status", "purpose")) data[[v]] = factor(data[[v]])
data$saving_accounts = factor(data$saving_accounts, levels = c("none", "low", "moderate", "high", "very_high"))
data$current_account = factor(data$current_account, levels = c("none", "low", "moderate", "very_high"))
data$credit_risk = relevel(factor(data$credit_risk), ref = "bad")

#split 70% train / 30% test----
set.seed(123)
index = createDataPartition(data$credit_risk, p = 0.7, list = FALSE)
train = data[index, ]
test = data[-index, ]

#10-fold cross validation using AUC----
# set.seed(123) right before each train() so every model gets the same folds
trControl = trainControl(method = "cv",
                         number = 10,
                         classProbs = TRUE,
                         summaryFunction = twoClassSummary,
                         savePredictions = TRUE)

#save_results(): test the tuned model and save the results----
# Saves in results/: <slug>_metrics.csv (the metrics), <slug>_cv_folds.csv (AUC of each fold),
# <slug>_test_probs.csv (test predictions) and <slug>.rds (the model)
# and the tuning graph in graphs/Modeling/<number>_tuning_<slug>.png
save_results = function(model, name, slug, number) {
  test_time = system.time(pred_prob <- predict(model, newdata = test, type = "prob")$bad)
  # We get the class from the probability with the same 0.5 threshold for every model
  # (LogitBoost gives NA when the probability is exactly 0.5, and confusionMatrix just drops those rows)
  pred_class = factor(ifelse(pred_prob >= 0.5, "bad", "good"), levels = c("bad", "good"))
  cm = confusionMatrix(pred_class, test$credit_risk, positive = "bad")
  print(cm)
  auc = as.numeric(roc(test$credit_risk, pred_prob, levels = c("good", "bad"), direction = "<")$auc)
  cv_best = merge(model$results, model$bestTune)

  metrics = data.frame(
    Model = name,
    Method = model$method,
    Best_parameters = paste(names(model$bestTune), model$bestTune, sep = " = ", collapse = ", "),
    CV_AUC = cv_best$ROC, CV_Sensitivity = cv_best$Sens, CV_Specificity = cv_best$Spec,
    Test_Accuracy = unname(cm$overall["Accuracy"]),
    Test_Sensitivity = unname(cm$byClass["Sensitivity"]),
    Test_Specificity = unname(cm$byClass["Specificity"]),
    Test_Precision = unname(cm$byClass["Precision"]),
    Test_F1 = unname(cm$byClass["F1"]),
    Test_AUC = auc,
    # Training time = the whole train(): 10-fold cross validation for every value we test + the final model
    Train_seconds = unname(model$times$everything["elapsed"]),
    # Testing time = predicting the 284 applicants of the test set
    Test_seconds = unname(test_time["elapsed"])
  )
  print(metrics)

  write.csv(metrics, file.path("results", paste0(slug, "_metrics.csv")), row.names = FALSE)
  write.csv(data.frame(Model = name, model$resample[, c("Resample", "ROC", "Sens", "Spec")]),
            file.path("results", paste0(slug, "_cv_folds.csv")), row.names = FALSE)
  write.csv(data.frame(Model = name, truth = test$credit_risk, pred = pred_class, prob_bad = pred_prob),
            file.path("results", paste0(slug, "_test_probs.csv")), row.names = FALSE)
  saveRDS(model, file.path("results", paste0(slug, ".rds")))

  p = ggplot(model) +
    labs(title = paste(name, "- tuning"),
         subtitle = "AUC with 10-fold cross validation for each value tested",
         y = "AUC (cross validation)",
         caption = paste("Best:", metrics$Best_parameters)) +
    theme_project()
  print(p)
  save_graph(p, "Modeling", paste0(number, "_tuning_", slug))
  invisible(metrics)
}
