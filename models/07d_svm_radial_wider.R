# models/07d_svm_radial_wider.R - Radial SVM with a wider tuning (second round)
# Run from the 10_Final_Project folder: Rscript models/07d_svm_radial_wider.R
#
# In 07b_svm_radial.R the best sigma was 0.01, the lowest value we tested, so we go lower (smoother line)
# and we also test a bigger C

source("models/00_setup.R")

set.seed(123)
svm_radial_wider = train(credit_risk ~ ., data = train, method = "svmRadial", metric = "ROC",
                         trControl = trControl,
                         preProcess = c("center", "scale"),
                         tuneGrid = expand.grid(sigma = c(0.001, 0.003, 0.005, 0.01, 0.02),
                                                C = c(0.5, 1, 2, 4, 8)))
print(svm_radial_wider)

save_results(svm_radial_wider, "Radial SVM (wider tuning)", "svm_radial_wider", "07d")
