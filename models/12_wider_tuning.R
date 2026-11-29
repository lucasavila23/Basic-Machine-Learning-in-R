# models/12_wider_tuning.R - Compare the first tuning (lab ranges) with the wider tuning (second round)
# Run after the 03b, 05c, 07d and 07e files, from the 10_Final_Project folder: Rscript models/12_wider_tuning.R
#
# In the first round 4 models had their best value at the edge of the range we tested (or a parameter
# we never tuned), so we tested wider ranges for them. Here we check if it was worth it.
# Saves the sheet "Wider_tuning" in model_results.xlsx and graphs/Modeling/12_wider_tuning_auc.png

library(readxl)
library(writexl)
source("00_Graph_theme.R")

pairs = data.frame(first = c("adaboost", "logistic_regression", "svm_radial", "svm_polynomial"),
                   wider = c("adaboost_wider", "logistic_wider", "svm_radial_wider", "svm_polynomial_wider"),
                   Model = c("AdaBoost", "Logistic regression", "Radial SVM", "Polynomial SVM"))
read_metrics = function(slug) read.csv(file.path("results", paste0(slug, "_metrics.csv")))
cols = c("Best_parameters", "CV_AUC", "Test_AUC", "Test_Sensitivity", "Test_F1", "Train_seconds")

comparison = do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
  rbind(data.frame(Model = pairs$Model[i], Tuning = "First (lab ranges)", read_metrics(pairs$first[i])[cols]),
        data.frame(Model = pairs$Model[i], Tuning = "Wider", read_metrics(pairs$wider[i])[cols]))
}))
print(comparison, row.names = FALSE)

sheets = lapply(setNames(excel_sheets("model_results.xlsx"), excel_sheets("model_results.xlsx")),
                function(sh) read_excel("model_results.xlsx", sheet = sh))
sheets$Wider_tuning = comparison
write_xlsx(sheets, "model_results.xlsx")

#graph: AUC before and after the wider tuning----
auc_long = data.frame(Model = rep(comparison$Model, 2),
                      Tuning = rep(comparison$Tuning, 2),
                      Set = rep(c("Cross validation AUC (train set)", "Test AUC"), each = nrow(comparison)),
                      AUC = c(comparison$CV_AUC, comparison$Test_AUC))
p = ggplot(auc_long, aes(x = AUC, y = Model)) +
  geom_line(aes(group = Model), colour = "grey50", linewidth = 1) +
  geom_point(aes(colour = Tuning), size = 4) +
  geom_text(aes(label = sprintf("%.3f", AUC), colour = Tuning, vjust = ifelse(Tuning == "Wider", -1.2, 2.2)),
            size = 3, show.legend = FALSE) +
  facet_wrap(~ Set) +
  scale_colour_manual(NULL, values = c("First (lab ranges)" = "#9fb4c0", "Wider" = "#006BA2")) +
  scale_x_continuous(expand = expansion(mult = 0.15)) +
  labs(title = "Did the wider tuning help?",
       subtitle = "AUC with the lab ranges vs the wider ranges, for the 4 models whose best value was at the edge",
       x = "AUC", y = NULL) +
  theme_project() + theme(panel.spacing = unit(1.5, "lines"))
print(p)
save_graph(p, "Modeling", "12_wider_tuning_auc", width = 11)

#results----
# Logistic regression, radial SVM and polynomial SVM: the wider tuning chose exactly the same values as the first round
# (alpha 0.8 + lambda 0.02, sigma 0.01 + C 1, degree 2 + scale 0.01 + C 1). When we test values past
# the edge, the same value still wins, so the first round had already found the best. Same AUC, the first round was enough.
# (The test sensitivity of the polynomial SVM changes a bit, 0.30 -> 0.33, with the same parameters, because
# the SVM probabilities have some randomness inside. The AUC is the same.)
# AdaBoost: the best changed to iter 200, maxdepth 2, nu 0.2, but the AUC is the same (test 0.747 both,
# cross validation 0.750 vs 0.751). The top 6 combinations are between 0.748 and 0.750, so the differences are only noise.
# It catches a few more bad applicants (sensitivity 0.39 -> 0.44, F1 0.47 -> 0.50) but it takes 4 times longer to train (184 s vs 42 s).
# Conclusion: the wider tuning does not improve the models. We keep the first round (lab ranges), which is simpler and faster.
# The limit is the data (only 9 variables and 663 applicants to train on), not the parameters
