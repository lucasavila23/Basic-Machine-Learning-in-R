# models/03_adaboost.R - AdaBoost (ada)
# Run from the 10_Final_Project folder: Rscript models/03_adaboost.R
#
# Boosting builds the trees one after the other, and each new tree focuses on the applicants the previous ones got wrong.
# We tune maxdepth from 1 to 4 and iter from 50 to 100 with an increment of 25, and fix nu = 0.1 (learning rate) like in the lab

source("models/00_setup.R")

set.seed(123)
tree_ada = train(credit_risk ~ ., data = train, method = "ada", metric = "ROC",
                 trControl = trControl,
                 tuneGrid = expand.grid(maxdepth = seq(1, 4, by = 1),
                                        iter = seq(50, 100, by = 25),
                                        nu = 0.1))
print(tree_ada)

save_results(tree_ada, "AdaBoost", "adaboost", "03")
