# models/11_all_evaluations.R - All the evaluation metrics from class for every model
# Run after the model files, from the 10_Final_Project folder: Rscript models/11_all_evaluations.R
# It uses the test predictions saved in results/*_test_probs.csv, so nothing is trained again
# Saves results/all_evaluations.csv and the sheet "All_evaluations" in model_results.xlsx

library(caret)
library(pROC)
library(readxl)
library(writexl)

slugs = c("decision_tree", "random_forest", "adaboost", "knn", "logistic_regression",
          "boosted_logistic", "linear_svm", "svm_radial", "svm_polynomial", "neural_network")

#what each metric tells us and if it works for our problem----
# Confusion matrix (bad caught / bad missed / good rejected / good accepted): the base of all the others.
#   Works: shows the two types of mistakes. For a bank, a bad applicant we miss (does not pay back)
#   costs more than a good applicant we reject (we only lose the interest).
# Accuracy: % of correct predictions.
#   Does not work well here: 69% of the applicants are good, so saying "good" to everyone already gives 0.69
# No information rate (NIR): the accuracy of always saying the majority class (good) = 0.687.
#   Works as the minimum: a model is only useful if its accuracy is above it (p-value < 0.05)
# Kappa: how much better the model is than predicting at random (1 = perfect, 0 or less = useless).
#   Works: it takes into account the imbalance of the classes
# Sensitivity (recall): % of the bad applicants we catch. Works: it is the class we care about the most
# Specificity: % of the good applicants we accept. Works with sensitivity, alone it rewards saying "good" to everyone
# Precision: of the applicants we flag as bad, % that are really bad. Works: too low = we reject too many good clients
# NPV: of the applicants we accept, % that are really good. Works: it is the quality of the loans we give
# Balanced accuracy: average of sensitivity and specificity. Works: it is accuracy without the imbalance problem
# F1: mix of precision and sensitivity. Works: it only looks at the bad class, the one we want to find
# McNemar p-value: compares the number of false positives with false negatives.
#   p < 0.05 means the model makes much more of one type of mistake
# AUC: area under the ROC curve, how well the model ranks bad above good for every threshold.
#   Works: it does not depend on the 0.5 threshold or on the imbalance, that is why we tuned with it
# Lift (value = 80): % of applicants the bank has to check, most risky first, to find 80% of the bad ones.
#   Works: it is the most practical for the bank (random would be 80%, lower = better).
#   Like AUC it only uses the ranking, not the 0.5 threshold

# % of applicants the bank has to check (most risky first) to find 80% of the bad ones (lift chart, value = 80)
lift_80 = function(truth, prob) {
  found = cumsum(truth[order(-prob)] == "bad") / sum(truth == "bad")
  which(found >= 0.8)[1] / length(truth)
}

evals = do.call(rbind, lapply(slugs, function(s) {
  d = read.csv(file.path("results", paste0(s, "_test_probs.csv")))
  d$truth = factor(d$truth, levels = c("bad", "good"))
  d$pred = factor(d$pred, levels = c("bad", "good"))
  cm = confusionMatrix(d$pred, d$truth, positive = "bad")
  data.frame(
    Model = d$Model[1],
    Bad_caught = cm$table["bad", "bad"],          # true positives
    Bad_missed = cm$table["good", "bad"],         # false negatives
    Good_rejected = cm$table["bad", "good"],      # false positives
    Good_accepted = cm$table["good", "good"],     # true negatives
    Accuracy = cm$overall[["Accuracy"]],
    No_information_rate = cm$overall[["AccuracyNull"]],
    P_value_accuracy_vs_NIR = cm$overall[["AccuracyPValue"]],
    Kappa = cm$overall[["Kappa"]],
    Sensitivity = cm$byClass[["Sensitivity"]],
    Specificity = cm$byClass[["Specificity"]],
    Precision = cm$byClass[["Precision"]],
    NPV = cm$byClass[["Neg Pred Value"]],
    Balanced_accuracy = cm$byClass[["Balanced Accuracy"]],
    F1 = cm$byClass[["F1"]],
    McNemar_p_value = cm$overall[["McnemarPValue"]],
    AUC = as.numeric(roc(d$truth, d$prob_bad, levels = c("good", "bad"), direction = "<", quiet = TRUE)$auc),
    Checked_to_find_80pct_bad = lift_80(d$truth, d$prob_bad))
}))
evals = evals[order(-evals$AUC), ]
rownames(evals) = NULL
print(format(evals, digits = 2), row.names = FALSE)

write.csv(evals, "results/all_evaluations.csv", row.names = FALSE)
sheets = lapply(setNames(excel_sheets("model_results.xlsx"), excel_sheets("model_results.xlsx")),
                function(sh) read_excel("model_results.xlsx", sheet = sh))
sheets$All_evaluations = evals
write_xlsx(sheets, "model_results.xlsx")

#results (test set, 284 applicants, 89 bad)----
# - Accuracy: no model is clearly above the NIR of 0.687 (all p-values > 0.05, the best is the decision tree
#   with 0.729, p = 0.07), so accuracy alone would say the models are not better than saying "good" to everyone.
#   That is why we do not use it to choose.
# - The ranking is good but the 0.5 threshold is too high for the bad class: most models miss more than 60% of the
#   bad applicants (sensitivity 0.26-0.39) and McNemar p < 0.05 for 9 of the 10 models (much more bad missed than good rejected).
#   In this case kNN is the worst, it only catches 7 of the 89 bad (sensitivity 0.08, kappa 0.05).
# - AUC: AdaBoost is the best (0.747), but the top 7 are very close (0.729-0.747).
# - Lift: random forest needs to check the fewest applicants to find 80% of the bad ones (52%), AdaBoost and
#   logistic regression 54%, compared to 80% at random.
# - Kappa, balanced accuracy, F1 and sensitivity: the neural network is the best (kappa 0.36, balanced accuracy 0.69,
#   F1 0.58, catches 57 of the 89 bad), because its probabilities are less pushed towards "good" at the 0.5 threshold.
#   It rejects more good applicants (50), but for a bank that is the cheaper mistake.
# - Boosted logistic catches many bad too (0.61) but has the lowest AUC (0.683) and accuracy below the NIR.
# Conclusion: AdaBoost ranks the applicants best (AUC) and is our main choice, with random forest very close (best lift).
# Since all the models miss many bad applicants at 0.5, a lower threshold would help the bank,
# the neural network shows the trade-off: more bad caught for more good rejected
