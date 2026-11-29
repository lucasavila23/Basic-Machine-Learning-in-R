# models/07c_svm_polynomial.R - Support vector machine with a polynomial kernel (svmPoly)
# Run from the 10_Final_Project folder: Rscript models/07c_svm_polynomial.R
#
# Third kernel we try: the polynomial kernel lets the line bend by combining variables (for example amount x duration).
# We tune degree (2 or 3, how much the line can bend), scale (how much the combinations count) and C (cost of a mistake).
# We stop at degree 3 because a higher degree is slower and overfits more. We standardize the data like in the linear SVM

source("models/00_setup.R")

set.seed(123)
svm_poly = train(credit_risk ~ ., data = train, method = "svmPoly", metric = "ROC",
                 trControl = trControl,
                 preProcess = c("center", "scale"),
                 tuneGrid = expand.grid(degree = c(2, 3), scale = c(0.01, 0.1), C = c(0.1, 0.5, 1)))
print(svm_poly)

save_results(svm_poly, "Polynomial SVM", "svm_polynomial", "07c")
