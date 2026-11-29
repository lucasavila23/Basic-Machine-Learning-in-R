# models/05_logistic_regression.R - Logistic regression (glmnet)
# Run from the 10_Final_Project folder: Rscript models/05_logistic_regression.R
#
# Logistic regression fits an S-curve p(x) = 1 / (1 + e^-(b0 + b1*x)) to get the probability of being bad,
# and the coefficients are easy to interpret, which is why it is the classic model for credit.
# glmnet adds a penalty to the coefficients: lambda is the size of the penalty (fixed at 0.02 like in the lab)
# and alpha goes from ridge (0) to lasso (1). We tune alpha from 0 to 1 with an increment of 0.1.
# The assumptions of this model are checked in 05b_logistic_assumptions.R

source("models/00_setup.R")

set.seed(123)
logistic = train(credit_risk ~ ., data = train, method = "glmnet", family = "binomial",
                 metric = "ROC", trControl = trControl,
                 tuneGrid = expand.grid(alpha = seq(0, 1, by = 0.1), lambda = 0.02))
print(logistic)

save_results(logistic, "Logistic regression", "logistic_regression", "05")
