# models/13_max_auc.R - Going all out: every model and big tuning grids, looking for the highest AUC
# Run from the 10_Final_Project folder: Rscript models/13_max_auc.R  (takes a while, uses 7 cores)
#
# This is NOT the lab-style part of the project, it is an extra to see how far the AUC can go.
# Besides the models from class we try others caret has (gbm, ranger, C5.0, PLS, naive Bayes, LDA, stepwise logistic)
# and, at the end, the average of the probabilities of the 3 best models (an ensemble).
# Important: we choose the best model by the cross validation AUC, NOT by the test AUC.
# If we chose by the test AUC after trying 20 models, the winner would look better than it really is
# (we would be tuning on the test set). The test set is only used to report the result at the end.
# Saves results/max_auc_results.csv, the sheet "Max_AUC" in model_results.xlsx,
# the models in results/max_auc/ and graphs/Modeling/13_max_auc_models.png

source("models/00_setup.R")
library(doParallel)
library(readxl)
library(writexl)
dir.create("results/max_auc", showWarnings = FALSE)

cl = makePSOCKcluster(7)
registerDoParallel(cl)

# Same 10 folds for every model (fixed with createFolds, so it also works in parallel)
set.seed(123)
folds = createFolds(train$credit_risk, k = 10, returnTrain = TRUE)
ctrl = trainControl(method = "cv", index = folds, classProbs = TRUE,
                    summaryFunction = twoClassSummary, savePredictions = "final")
ctrl_random = ctrl
ctrl_random$search = "random"

#the models and their grids----
specs = list(
  list(name = "Logistic regression (glm)", method = "glm"),
  list(name = "Logistic regression stepwise (AIC)", method = "glmStepAIC", extra = list(trace = FALSE)),
  list(name = "Logistic regression (glmnet)", method = "glmnet",
       grid = expand.grid(alpha = seq(0, 1, 0.05), lambda = 10^seq(-4, 0, length.out = 30))),
  list(name = "LDA", method = "lda"),
  list(name = "PLS", method = "pls", grid = expand.grid(ncomp = 1:15)),
  list(name = "Naive Bayes", method = "naive_bayes",
       grid = expand.grid(laplace = 0:2, usekernel = c(TRUE, FALSE), adjust = c(0.5, 1, 1.5, 2))),
  list(name = "Decision tree", method = "rpart", grid = expand.grid(cp = seq(0, 0.1, 0.002))),
  list(name = "C5.0", method = "C5.0",
       grid = expand.grid(trials = c(1, 5, 10, 20, 50, 100), model = c("tree", "rules"), winnow = c(TRUE, FALSE))),
  list(name = "Random forest", method = "rf", grid = expand.grid(mtry = 1:15), extra = list(ntree = 1000)),
  list(name = "Random forest (ranger)", method = "ranger",
       grid = expand.grid(mtry = 1:12, splitrule = c("gini", "extratrees"), min.node.size = c(1, 5, 10, 20, 40)),
       extra = list(num.trees = 1000)),
  list(name = "AdaBoost", method = "ada",
       grid = expand.grid(maxdepth = 1:5, iter = c(50, 100, 200, 300), nu = c(0.01, 0.05, 0.1, 0.2))),
  list(name = "Gradient boosting (gbm)", method = "gbm",
       grid = expand.grid(n.trees = seq(100, 1500, 100), interaction.depth = 1:5,
                          shrinkage = c(0.005, 0.01, 0.05, 0.1), n.minobsinnode = c(5, 10, 20)),
       extra = list(verbose = FALSE)),
  # XGBoost is not here: the xgboost version on CRAN (3.x) does not work with caret's "xgbTree", gbm covers the same idea
  list(name = "Boosted logistic", method = "LogitBoost", grid = expand.grid(nIter = seq(5, 300, 5))),
  list(name = "kNN", method = "knn", scale = TRUE, grid = expand.grid(k = seq(1, 151, 2))),
  list(name = "Linear SVM", method = "svmLinear", scale = TRUE, grid = expand.grid(C = 2^seq(-10, 4))),
  list(name = "Radial SVM", method = "svmRadial", scale = TRUE,
       grid = expand.grid(sigma = 2^seq(-12, -2), C = 2^seq(-4, 6))),
  list(name = "Polynomial SVM", method = "svmPoly", scale = TRUE,
       grid = expand.grid(degree = 2:4, scale = 10^seq(-4, -1, length.out = 6), C = 2^seq(-4, 4, 2))),
  list(name = "Neural network (nnet)", method = "nnet", scale = TRUE,
       grid = expand.grid(size = 1:10, decay = c(0, 0.001, 0.01, 0.1, 0.5, 1)),
       extra = list(trace = FALSE, maxit = 1000, MaxNWts = 5000))
)

#train every model----
# tryCatch so one model that fails does not stop the others
results = list()
for (sp in specs) {
  cat("\n====", sp$name, "\n")
  args = c(list(form = credit_risk ~ ., data = train, method = sp$method, metric = "ROC",
                trControl = if (is.null(sp$random)) ctrl else ctrl_random),
           if (!is.null(sp$grid)) list(tuneGrid = sp$grid),
           if (!is.null(sp$random)) list(tuneLength = sp$random),
           if (isTRUE(sp$scale)) list(preProcess = c("center", "scale")),
           sp$extra)
  set.seed(123)
  model = tryCatch(do.call(caret::train, args), error = function(e) { cat("FAILED:", conditionMessage(e), "\n"); NULL })
  if (is.null(model)) next
  test_time = system.time(prob <- predict(model, newdata = test, type = "prob")$bad)
  pred = factor(ifelse(prob >= 0.5, "bad", "good"), levels = c("bad", "good"))
  cm = confusionMatrix(pred, test$credit_risk, positive = "bad")
  best = merge(model$results, model$bestTune)
  results[[sp$name]] = list(model = model, prob = prob)
  saveRDS(model, file.path("results/max_auc", paste0(model$method, ".rds")))
  row = data.frame(Model = sp$name, Method = sp$method,
                   Combinations_tested = nrow(model$results),
                   Best_parameters = paste(names(model$bestTune), sapply(model$bestTune, as.character), sep = " = ", collapse = ", "),
                   CV_AUC = best$ROC,
                   Test_AUC = as.numeric(roc(test$credit_risk, prob, levels = c("good", "bad"), direction = "<", quiet = TRUE)$auc),
                   Test_Sensitivity = cm$byClass[["Sensitivity"]], Test_Specificity = cm$byClass[["Specificity"]],
                   Test_F1 = cm$byClass[["F1"]],
                   Train_seconds = unname(model$times$everything["elapsed"]), Test_seconds = unname(test_time["elapsed"]))
  print(row)
  results[[sp$name]]$row = row
}
stopCluster(cl)

table_max = do.call(rbind, lapply(results, `[[`, "row"))

#ensemble: average of the probabilities of the 3 best models by cross validation AUC----
top3 = table_max$Model[order(-table_max$CV_AUC)][1:3]
# CV AUC of the ensemble: average the out-of-fold probabilities of the 3 models (same folds, same rows)
oof = lapply(top3, function(m) {
  p = results[[m]]$model$pred
  p = p[order(p$rowIndex), ]
  p
})
oof_prob = rowMeans(sapply(oof, function(p) p$bad))
ens_cv_auc = as.numeric(roc(oof[[1]]$obs, oof_prob, levels = c("good", "bad"), direction = "<", quiet = TRUE)$auc)
ens_prob = rowMeans(sapply(top3, function(m) results[[m]]$prob))
ens_pred = factor(ifelse(ens_prob >= 0.5, "bad", "good"), levels = c("bad", "good"))
ens_cm = confusionMatrix(ens_pred, test$credit_risk, positive = "bad")
table_max = rbind(table_max, data.frame(
  Model = "Ensemble (average of top 3)", Method = "average", Combinations_tested = NA,
  Best_parameters = paste(top3, collapse = " + "), CV_AUC = ens_cv_auc,
  Test_AUC = as.numeric(roc(test$credit_risk, ens_prob, levels = c("good", "bad"), direction = "<", quiet = TRUE)$auc),
  Test_Sensitivity = ens_cm$byClass[["Sensitivity"]], Test_Specificity = ens_cm$byClass[["Specificity"]],
  Test_F1 = ens_cm$byClass[["F1"]],
  Train_seconds = sum(table_max$Train_seconds[table_max$Model %in% top3]),
  Test_seconds = sum(table_max$Test_seconds[table_max$Model %in% top3])))

table_max = table_max[order(-table_max$CV_AUC), ]
rownames(table_max) = NULL
print(table_max)
write.csv(table_max, "results/max_auc_results.csv", row.names = FALSE)
sheets = lapply(setNames(excel_sheets("model_results.xlsx"), excel_sheets("model_results.xlsx")),
                function(sh) read_excel("model_results.xlsx", sheet = sh))
sheets$Max_AUC = table_max
write_xlsx(sheets, "model_results.xlsx")

#graph: cross validation AUC and test AUC of every model----
auc_long = data.frame(Model = factor(rep(table_max$Model, 2), levels = rev(table_max$Model)),
                      Set = rep(c("Cross validation AUC (used to choose)", "Test AUC (only to report)"), each = nrow(table_max)),
                      AUC = c(table_max$CV_AUC, table_max$Test_AUC),
                      Best = rep(table_max$Model == table_max$Model[1], 2))
p = ggplot(auc_long, aes(x = Model, y = AUC, fill = Best)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.3f", AUC)), hjust = -0.15, size = 3) +
  coord_flip(ylim = c(0.6, 0.8)) +
  facet_wrap(~ Set) +
  scale_fill_manual(values = c(`TRUE` = "#006BA2", `FALSE` = "#9fb4c0"), guide = "none") +
  labs(title = "Going all out: every model with big tuning grids",
       subtitle = "Sorted by cross validation AUC; dark blue = best by cross validation; axis starts at 0.6",
       x = NULL, y = "AUC") +
  theme_project() + theme(panel.spacing = unit(1.5, "lines"))
print(p)
save_graph(p, "Modeling", "13_max_auc_models", width = 11, height = 7)

#results (about 40 minutes on 7 cores, 19 models, ~2,300 combinations)----
# Best by cross validation AUC: gradient boosting (gbm) with 0.764 (n.trees 200, interaction.depth 1, shrinkage 0.05),
# then the ensemble of the top 3 (0.763), AdaBoost (0.761) and ranger (0.758).
# On the test set they all land between 0.741 and 0.747: the ensemble 0.747, gbm 0.742, AdaBoost 0.742.
# Our lab-style AdaBoost (03_adaboost.R) already had 0.747 on the test set, so going all out gains nothing on new applicants.
# The cross validation AUC goes up (0.751 -> 0.764) but the test AUC does not: trying ~2,300 combinations and keeping the best
# picks some that are lucky on the folds, so the cross validation AUC of the winner is a bit too optimistic.
# Even a plain glm with no tuning gets 0.739 on the test set. All the models are between 0.70 and 0.75,
# so the limit is the information in the 9 variables, not the model or the parameters.
# kNN (k = 107) and naive Bayes never predict "bad" at the 0.5 threshold (sensitivity 0), even if their AUC is 0.70-0.73.
# Conclusion: we keep the simple lab-style models for the report; this file shows that a lot more tuning does not help
