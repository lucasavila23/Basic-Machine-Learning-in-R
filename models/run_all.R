# models/run_all.R - Run all the model files again and save how long each one takes
# Run from the 10_Final_Project folder: Rscript models/run_all.R
# (13_max_auc.R is not included because it takes ~40 minutes, run it by itself)
# The times go to results/run_times.csv (they include loading the packages and the data,
# the training and testing time alone are in each *_metrics.csv)

scripts = c("models/01_decision_tree.R", "models/02_random_forest.R", "models/03_adaboost.R",
            "models/04_knn.R", "models/05_logistic_regression.R", "models/05b_logistic_assumptions.R",
            "models/06_boosted_logistic.R", "models/07_linear_svm.R", "models/07b_svm_radial.R",
            "models/07c_svm_polynomial.R", "models/08_neural_network.R", "models/03b_adaboost_wider.R",
            "models/05c_logistic_wider.R", "models/07d_svm_radial_wider.R", "models/07e_svm_polynomial_wider.R",
            "models/09_model_graphs.R", "models/10_compare_models.R", "models/11_all_evaluations.R", "models/12_wider_tuning.R")

times = data.frame(Script = scripts, Seconds = NA, Status = NA)
for (i in seq_along(scripts)) {
  cat("Running", scripts[i], "... ")
  t = system.time(status <- system2("Rscript", scripts[i], stdout = FALSE, stderr = FALSE))
  times$Seconds[i] = round(t["elapsed"], 1)
  times$Status[i] = ifelse(status == 0, "ok", "FAILED")
  cat(times$Status[i], times$Seconds[i], "s\n")
}
times = rbind(times, data.frame(Script = "TOTAL", Seconds = sum(times$Seconds), Status = ""))
print(times)
write.csv(times, "results/run_times.csv", row.names = FALSE)
