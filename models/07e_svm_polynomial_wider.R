# models/07e_svm_polynomial_wider.R - Polynomial SVM with a wider tuning (second round)
# Run from the 10_Final_Project folder: Rscript models/07e_svm_polynomial_wider.R
#
# In 07c_svm_polynomial.R the best was degree 2, scale 0.01 and C 1, all at the edge of what we tested.
# Here we test a smaller scale and a bigger C (degree 1 would be the linear SVM, which we already have)

source("models/00_setup.R")

set.seed(123)
svm_poly_wider = train(credit_risk ~ ., data = train, method = "svmPoly", metric = "ROC",
                       trControl = trControl,
                       preProcess = c("center", "scale"),
                       tuneGrid = expand.grid(degree = c(2, 3),
                                              scale = c(0.001, 0.005, 0.01),
                                              C = c(0.5, 1, 2, 4)))
print(svm_poly_wider)

save_results(svm_poly_wider, "Polynomial SVM (wider tuning)", "svm_polynomial_wider", "07e")
