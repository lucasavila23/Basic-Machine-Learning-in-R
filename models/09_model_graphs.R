# models/09_model_graphs.R - Graphs of each model and of its results on the test set
# Run after the model files (it uses the models saved in results/*.rds)
# Run from the 10_Final_Project folder: Rscript models/09_model_graphs.R
#
# For every model it saves in graphs/Modeling/:
#   <NN>_evaluation_<slug>.png  ROC curve + confusion matrix on the test set
#   <NN>_importance_<slug>.png  variable importance (varImp)
#   <NN>_model_<slug>.png       a graph of the model itself when there is one:
#     decision tree -> the tree (made in 01_decision_tree.R)
#     random forest -> error as we add trees
#     logistic regression -> coefficients
#     kNN -> test applicants by duration and amount, coloured by the kNN risk
#     linear SVM -> weight of each variable in the line
#     neural network -> the network
#   (radial and polynomial SVM do not have one weight per variable because the line is curved,
#    and AdaBoost and boosted logistic are many small trees, so they only get importance and evaluation)

source("models/00_setup.R")
library(patchwork)
library(NeuralNetTools)

model_files = data.frame(
  number = c("01", "02", "03", "04", "05", "06", "07", "07b", "07c", "08"),
  slug = c("decision_tree", "random_forest", "adaboost", "knn", "logistic_regression",
           "boosted_logistic", "linear_svm", "svm_radial", "svm_polynomial", "neural_network"),
  name = c("Decision tree", "Random forest", "AdaBoost", "kNN", "Logistic regression",
           "Boosted logistic", "Linear SVM", "Radial SVM", "Polynomial SVM", "Neural network"))

# These models have their own importance, for the others caret uses the AUC of each variable alone
model_based_importance = c("rpart", "rf", "ada", "glmnet")

for (i in seq_len(nrow(model_files))) {
  number = model_files$number[i]; slug = model_files$slug[i]; name = model_files$name[i]
  model = readRDS(file.path("results", paste0(slug, ".rds")))
  probs = read.csv(file.path("results", paste0(slug, "_test_probs.csv")))
  probs$truth = factor(probs$truth, levels = c("bad", "good"))
  probs$pred = factor(probs$pred, levels = c("bad", "good"))

  #evaluation: ROC curve + confusion matrix----
  r = roc(probs$truth, probs$prob_bad, levels = c("good", "bad"), direction = "<")
  roc_df = data.frame(FPR = 1 - r$specificities, TPR = r$sensitivities)
  p_roc = ggplot(roc_df, aes(x = FPR, y = TPR)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
    geom_step(colour = "#006BA2", linewidth = 1, direction = "vh") +
    coord_equal() +
    labs(title = sprintf("ROC curve (AUC %.3f)", r$auc),
         subtitle = "Dashed line = random guessing",
         x = "False positive rate (1 - specificity)", y = "True positive rate (sensitivity)") +
    theme_project()

  cm = as.data.frame(table(Prediction = probs$pred, Reference = probs$truth))
  p_cm = ggplot(cm, aes(x = Reference, y = Prediction, fill = Freq)) +
    geom_tile(colour = "#d5e4eb", linewidth = 2) +
    geom_text(aes(label = Freq, colour = Freq > max(Freq) / 2), size = 7, fontface = "bold") +
    scale_fill_gradient("Applicants", low = "white", high = "#014d64") +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
    scale_y_discrete(limits = rev) +
    labs(title = "Confusion matrix (threshold 0.5)",
         subtitle = sprintf("Sensitivity %.2f, specificity %.2f",
                            mean(probs$pred[probs$truth == "bad"] == "bad"),
                            mean(probs$pred[probs$truth == "good"] == "good")),
         x = "Actual credit risk", y = "Predicted credit risk") +
    theme_project() + theme(panel.grid.major = element_blank(), legend.position = "none")

  p = (p_roc | p_cm) + plot_annotation(
    title = paste(name, "- test-set evaluation"),
    subtitle = paste("Best parameters:", paste(names(model$bestTune), model$bestTune, sep = " = ", collapse = ", ")),
    caption = "Test set: 284 applicants (30%); positive class = bad",
    theme = theme_project())
  print(p)
  save_graph(p, "Modeling", paste0(number, "_evaluation_", slug), width = 12, height = 6)

  #variable importance----
  imp = varImp(model)$importance
  imp = data.frame(Variable = rownames(imp), Importance = imp[, 1])
  p = ggplot(imp, aes(x = reorder(Variable, Importance), y = Importance)) +
    geom_col(width = 0.7, fill = "#014d64") +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(title = paste(name, "- variable importance"),
         subtitle = ifelse(model$method %in% model_based_importance,
                           "caret varImp() from the model itself, scaled 0-100",
                           "caret varImp(): AUC of each variable alone, scaled 0-100 (the model has no importance of its own)"),
         x = NULL, y = "Importance (0-100)") +
    theme_project()
  print(p)
  save_graph(p, "Modeling", paste0(number, "_importance_", slug), height = 6)
}

#model pictures----

# Random forest: error as we add trees (when the line is flat we have enough trees)
rf = readRDS("results/random_forest.rds")
err = as.data.frame(rf$finalModel$err.rate)
err_long = data.frame(Trees = rep(seq_len(nrow(err)), 3),
                      Error = c(err$OOB, err$bad, err$good),
                      Type = rep(c("Overall", "Bad applicants", "Good applicants"), each = nrow(err)))
p = ggplot(err_long, aes(x = Trees, y = Error, colour = Type)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual("Error rate", values = c("Overall" = "black",
                                               "Bad applicants" = risk_colors[["bad"]],
                                               "Good applicants" = risk_colors[["good"]])) +
  scale_y_continuous(labels = percent) +
  labs(title = "Random forest - error as we add trees",
       subtitle = paste0("Error on the applicants each tree did not see (mtry = ", rf$bestTune$mtry,
                         "); bad applicants are much harder to classify"),
       x = "Number of trees", y = "Error rate") +
  theme_project()
print(p)
save_graph(p, "Modeling", "02_model_random_forest")

# Logistic regression: coefficients with the best alpha and lambda = 0.02
# glmnet gives the coefficients for "good", so we change the sign to read them as "pushes towards bad"
# The numeric variables are per unit (not standardized)
lr = readRDS("results/logistic_regression.rds")
co = as.matrix(coef(lr$finalModel, s = lr$bestTune$lambda))
co = data.frame(Variable = rownames(co), Coefficient = -co[, 1])
co = co[co$Variable != "(Intercept)" & co$Coefficient != 0, ]
co$Direction = ifelse(co$Coefficient > 0, "bad", "good")
p = ggplot(co, aes(x = reorder(Variable, Coefficient), y = Coefficient, fill = Direction)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual("Pushes towards", values = risk_colors) +
  labs(title = "Logistic regression - coefficients",
       subtitle = paste0("Coefficients towards bad (alpha = ", lr$bestTune$alpha,
                         ", lambda = 0.02); the ones the penalty set to 0 are not shown"),
       caption = "Numeric variables are per unit (one year, one month, one unit of credit), so their bars look small",
       x = NULL, y = "Coefficient (positive = towards bad)") +
  theme_project()
print(p)
save_graph(p, "Modeling", "05_model_logistic_regression", height = 6)

# kNN has no formula, so we show the risk it gives to the test applicants on the two main
# numeric variables (the model uses all of them, this is only a view in 2D)
knn_probs = read.csv("results/knn_test_probs.csv")
knn_view = data.frame(test, prob_bad = knn_probs$prob_bad)
p = ggplot(knn_view, aes(x = credit_duration, y = credit_amount, colour = prob_bad, shape = credit_risk)) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_colour_gradient2("kNN P(bad)", low = risk_colors[["good"]], mid = "grey85",
                         high = risk_colors[["bad"]], midpoint = 0.5, limits = c(0, 1)) +
  scale_shape_manual("Actual risk", values = c(bad = 17, good = 16)) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "kNN - predicted risk of the test applicants",
       subtitle = paste0("k = ", readRDS("results/knn.rds")$bestTune$k,
                         " neighbours; 2D view of duration and amount (the model uses all 9 variables)"),
       x = "Credit duration (months)", y = "Credit amount") +
  theme_project() + theme(legend.key.width = unit(1.2, "cm"))
print(p)
save_graph(p, "Modeling", "04_model_knn")

# Linear SVM: weight of each variable (standardized) in the line that separates good and bad
svm = readRDS("results/linear_svm.rds")
fm = svm$finalModel
w = colSums(kernlab::coef(fm)[[1]] * kernlab::xmatrix(fm)[[1]])
# Check the sign against P(bad) so positive = towards bad
x_test = predict(svm$preProcess, as.data.frame(model.matrix(credit_risk ~ ., test)[, -1]))
svm_probs = read.csv("results/linear_svm_test_probs.csv")$prob_bad
if (cor(as.matrix(x_test[, names(w)]) %*% w, svm_probs) < 0) w = -w
sv = data.frame(Variable = names(w), Weight = w, Direction = ifelse(w > 0, "bad", "good"))
p = ggplot(sv, aes(x = reorder(Variable, Weight), y = Weight, fill = Direction)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual("Pushes towards", values = risk_colors) +
  labs(title = "Linear SVM - weight of each variable",
       subtitle = paste0("C = ", svm$bestTune$C, "; variables standardized, so we can compare the weights"),
       x = NULL, y = "Weight (positive = towards bad)") +
  theme_project()
print(p)
save_graph(p, "Modeling", "07_model_linear_svm", height = 6)

# Neural network: inputs, hidden layer and output
nn = readRDS("results/neural_network.rds")
png("graphs/Modeling/08_model_neural_network.png", width = 3000, height = 2000, res = 200, bg = "#d5e4eb")
plotnet(nn$finalModel, x_names = nn$coefnames, y_names = "credit risk",
        cex_val = 0.7, circle_cex = 3, pos_col = "#006BA2", neg_col = "#E3120B")
title(main = paste0("Neural network - ", nn$bestTune$layer1, " hidden neuron(s)"),
      sub = "Line width = weight size; blue = positive, red = negative")
dev.off()
