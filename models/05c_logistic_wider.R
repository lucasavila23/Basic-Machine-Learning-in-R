# models/05c_logistic_wider.R - Logistic regression with a wider tuning (second round)
# Run from the 10_Final_Project folder: Rscript models/05c_logistic_wider.R
#
# In 05_logistic_regression.R lambda (size of the penalty) was fixed at 0.02 like in the lab, so we never tuned it.
# Here we tune lambda together with alpha: a small lambda is almost a normal logistic regression,
# a big lambda pushes more coefficients to 0

source("models/00_setup.R")

set.seed(123)
logistic_wider = train(credit_risk ~ ., data = train, method = "glmnet", family = "binomial",
                       metric = "ROC", trControl = trControl,
                       tuneGrid = expand.grid(alpha = seq(0, 1, by = 0.1),
                                              lambda = c(0.001, 0.005, 0.01, 0.02, 0.05, 0.1)))
print(logistic_wider)

save_results(logistic_wider, "Logistic regression (wider tuning)", "logistic_wider", "05c")
