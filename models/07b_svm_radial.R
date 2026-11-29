# models/07b_svm_radial.R - Support vector machine with a radial kernel (svmRadial)
# Run from the 10_Final_Project folder: Rscript models/07b_svm_radial.R
#
# In class we only used the linear SVM, here we also try the other kernels to see if a curved line
# separates good and bad applicants better than a straight one.
# The radial kernel works a bit like kNN: applicants that are close to each other count more.
# We tune C (same as in the linear SVM) and sigma (how far each applicant has influence,
# a big sigma makes a very wiggly line that can overfit). We standardize the data like in the linear SVM

source("models/00_setup.R")

set.seed(123)
svm_radial = train(credit_risk ~ ., data = train, method = "svmRadial", metric = "ROC",
                   trControl = trControl,
                   preProcess = c("center", "scale"),
                   tuneGrid = expand.grid(C = c(0.25, 0.5, 1, 2, 4), sigma = c(0.01, 0.05, 0.1)))
print(svm_radial)

save_results(svm_radial, "Radial SVM", "svm_radial", "07b")
