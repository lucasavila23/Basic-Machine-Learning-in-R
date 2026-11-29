# models/01_decision_tree.R - Decision tree (rpart)
# Run from the 10_Final_Project folder: Rscript models/01_decision_tree.R
#
# A tree splits the data with simple if-then rules, so it is easy to explain why an applicant is flagged as bad.
# We tune cp (complexity parameter): a small cp gives a big tree that can overfit, a big cp gives a tiny tree.
# We test cp from 0 to 0.05 with an increment of 0.005 (smaller steps than in the lab because
# from 0.05 up the tree only has one split on this data)

source("models/00_setup.R")
library(rattle)

set.seed(123)
tree_rpart = train(credit_risk ~ ., data = train, method = "rpart", metric = "ROC",
                   trControl = trControl,
                   tuneGrid = expand.grid(cp = seq(0, 0.05, by = 0.005)))
print(tree_rpart)

# Plot the final tree
png("graphs/Modeling/01_model_decision_tree.png", width = 2400, height = 1500, res = 200)
fancyRpartPlot(tree_rpart$finalModel, main = "Decision tree for credit risk", sub = "")
dev.off()

save_results(tree_rpart, "Decision tree", "decision_tree", "01")
