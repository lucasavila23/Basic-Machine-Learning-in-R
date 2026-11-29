# models/06_boosted_logistic.R - Boosted logistic regression (LogitBoost)
# Run from the 10_Final_Project folder: Rscript models/06_boosted_logistic.R
#
# Same idea as boosting with trees but for logistic regression: each round focuses on the applicants that were wrong before.
# We tune nIter (number of rounds) from 10 to 100 with an increment of 10, too many rounds can overfit

source("models/00_setup.R")

set.seed(123)
logistic_boosted = train(credit_risk ~ ., data = train, method = "LogitBoost", metric = "ROC",
                         trControl = trControl,
                         tuneGrid = expand.grid(nIter = seq(10, 100, by = 10)))
print(logistic_boosted)

save_results(logistic_boosted, "Boosted logistic", "boosted_logistic", "06")
