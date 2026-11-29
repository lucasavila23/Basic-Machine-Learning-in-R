# models/05b_logistic_assumptions.R - Assumptions of logistic regression
# Run from the 10_Final_Project folder: Rscript models/05b_logistic_assumptions.R
#
# Logistic regression is the only one of our models that assumes something about the data.
# Trees, random forest, boosting, kNN, SVM and the neural network do not, they only need the data standardized (kNN, SVM, NN).
# Some assumptions we can check before training (1, 2, 3), but to see if the S-curve fits (4)
# we need to train the model first, so we use a normal glm() on the train set (same model as glmnet but without the penalty)

source("models/00_setup.R")

glm_model = glm(credit_risk == "bad" ~ ., data = train, family = binomial)
summary(glm_model)

#1. Target with two classes----
table(train$credit_risk) # OK, only bad and good

#2. Each row is a different applicant----
sum(duplicated(train)) # OK, 0 duplicates

#3. Predictors not too correlated----
cor(train[, c("age", "credit_amount", "credit_duration")])
# OK, the highest is credit_amount vs credit_duration with 0.63, which is moderate (Session 3-5, slide 31),
# that is why we kept both in 02_Data_cleaning.R

#4. The S-curve fits each numeric variable----
# If the S-curve fits, the bad rate (on the logistic scale) goes up or down in a straight line with the variable.
# Graph: we cut each variable in 10 groups with the same number of applicants and plot the bad rate of each group
num_vars = c(age = "Age (years)", credit_amount = "Credit amount", credit_duration = "Credit duration (months)")

# Test: we add a curved version of each variable (x * log(x)) to the model,
# if it is significant (p < 0.05) the straight line is not enough for that variable
curve_test = glm(credit_risk == "bad" ~ . + I(age * log(age)) + I(credit_amount * log(credit_amount)) +
                   I(credit_duration * log(credit_duration)), data = train, family = binomial)
curve_p = summary(curve_test)$coefficients[grep("log", rownames(summary(curve_test)$coefficients)), "Pr(>|z|)"]
curve_p

groups = do.call(rbind, lapply(names(num_vars), function(v) {
  cuts = cut(train[[v]], breaks = unique(quantile(train[[v]], 0:10 / 10)), include.lowest = TRUE)
  agg = aggregate(cbind(x = train[[v]], bad = train$credit_risk == "bad") ~ cuts, FUN = mean)
  data.frame(Variable = num_vars[[v]], x = agg$x, bad_rate = qlogis(agg$bad))
}))
groups$Variable = factor(groups$Variable, levels = num_vars,
                         labels = sprintf("%s (p = %.2f)", num_vars, curve_p))
p = ggplot(groups, aes(x = x, y = bad_rate)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey40", linetype = "dashed") +
  geom_point(size = 3, colour = "#E3120B") +
  facet_wrap(~ Variable, scales = "free_x") +
  scale_x_continuous(labels = label_comma()) +
  labs(title = "Logistic regression - does the S-curve fit each numeric variable?",
       subtitle = "Points = bad rate of 10 groups of applicants (logistic scale); dashed = straight line; p < 0.05 = does not fit well",
       x = "Average of the group", y = "Bad rate (logistic scale)") +
  theme_project() + theme(panel.spacing = unit(1.5, "lines"))
print(p)
save_graph(p, "Modeling", "05b_assumption_s_curve", width = 11)

#conclusion----
# 1, 2 and 3 are OK.
# 4: OK for age (p = 0.40) but not for credit_amount (p = 0.007) and credit_duration (p = 0.012),
# the effect of these two is not a straight line, so logistic regression can miss part of it.
# The tree models do not have this problem. We still keep logistic regression because it is
# easy to interpret, and we compare it with the other models on the test set
