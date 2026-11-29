# models/03b_adaboost_wider.R - AdaBoost with a wider tuning (second round)
# Run from the 10_Final_Project folder: Rscript models/03b_adaboost_wider.R
#
# In 03_adaboost.R the best iter was 100, the highest value we tested, so the best could be higher.
# Here we test iter up to 200 and we also tune nu (learning rate) instead of fixing it at 0.1.
# maxdepth 1 was never good in the first round, so we start at 2

source("models/00_setup.R")

set.seed(123)
ada_wider = train(credit_risk ~ ., data = train, method = "ada", metric = "ROC",
                  trControl = trControl,
                  tuneGrid = expand.grid(maxdepth = 2:4,
                                         iter = c(100, 150, 200),
                                         nu = c(0.05, 0.1, 0.2)))
print(ada_wider)

save_results(ada_wider, "AdaBoost (wider tuning)", "adaboost_wider", "03b")
