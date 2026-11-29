# models/04_knn.R - k-nearest neighbours (knn)
# Run from the 10_Final_Project folder: Rscript models/04_knn.R
#
# kNN looks at the k most similar applicants (Euclidean distance) and takes the vote of their good/bad label.
# We tune k from 3 to 31, only odd numbers so the vote can never be a tie.
# We standardize the data (center and scale) because it uses distances, if not credit_amount
# (thousands) would count much more than age

source("models/00_setup.R")

set.seed(123)
knn_model = train(credit_risk ~ ., data = train, method = "knn", metric = "ROC",
                  trControl = trControl,
                  preProcess = c("center", "scale"),
                  tuneGrid = expand.grid(k = seq(3, 31, by = 2)))
print(knn_model)

save_results(knn_model, "kNN", "knn", "04")
