# models/07_linear_svm.R - Support vector machine with a linear kernel (svmLinear)
# Run from the 10_Final_Project folder: Rscript models/07_linear_svm.R
#
# SVM looks for the line that leaves the biggest margin between good and bad applicants.
# We tune C (the cost of a mistake): small C gives a wide margin that allows some errors,
# big C gives a narrow margin that follows the training data and can overfit.
# We standardize the data (center and scale) because the margin is a distance

source("models/00_setup.R")

set.seed(123)
svm_model = train(credit_risk ~ ., data = train, method = "svmLinear", metric = "ROC",
                  trControl = trControl,
                  preProcess = c("center", "scale"),
                  tuneGrid = expand.grid(C = c(0.01, 0.05, 0.1, 0.5, 1)))
print(svm_model)

save_results(svm_model, "Linear SVM", "linear_svm", "07")
