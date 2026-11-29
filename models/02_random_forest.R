# models/02_random_forest.R - Random forest (rf)
# Run from the 10_Final_Project folder: Rscript models/02_random_forest.R
#
# One tree changes a lot with the data, so random forest grows many trees (bagging) and takes the vote of all of them.
# We tune mtry (how many variables each split can choose from), testing from 2 to 8 with an increment of 1 like in the lab

source("models/00_setup.R")

set.seed(123)
tree_rf = train(credit_risk ~ ., data = train, method = "rf", metric = "ROC",
                trControl = trControl,
                tuneGrid = expand.grid(mtry = seq(2, 8, by = 1)))
print(tree_rf)

save_results(tree_rf, "Random forest", "random_forest", "02")
