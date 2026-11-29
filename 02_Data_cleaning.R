# 02_Data_cleaning.R - Clean the credit data and save credit_clean.xlsx
# Run from the 10_Final_Project folder.

library(readxl)
library(writexl)

data = read_excel("group_project 2026.xlsx")

#step1: drop the row index----
# First column is a 0..946 counter with no information
data = data[, -1]

#step2: fix column names----
names(data)[names(data) == "credit_ammount"] = "credit_amount"
names(data)[names(data) == "credit_drations"] = "credit_duration"

#step3: missing values----
# saving_accounts (171) and current_account (372) hold the text "NA".
# 372 rows is ~39% of the data, so dropping or imputing would lose/invent a lot.
# In this dataset "NA" means the applicant has no such account, and it has its own
# bad rate in the EDA, so we keep it as its own category "none".
data$saving_accounts[data$saving_accounts == "NA"] = "none"
data$current_account[data$current_account == "NA"] = "none"
colSums(data == "NA")  # all 0 now

#step4: check for duplicates and impossible values----
sum(duplicated(data))  # 0
summary(data[, c("age", "credit_amount", "credit_duration")])  # all ranges plausible
# Amount and duration are skewed but the large values are real loans, so we keep them.
# Scaling is done later inside caret (preProcess = c("center","scale")).

#step5: types----
# job_status is a code (0-3), not a quantity -> factor
data$job_status = factor(data$job_status, levels = 0:3,
                         labels = c("unskilled_nonres", "unskilled_res", "skilled", "highly_skilled"))
data$gender = factor(data$gender)
data$housing_status = factor(data$housing_status)
data$saving_accounts = factor(data$saving_accounts,
                              levels = c("none", "low", "moderate", "high", "very high"))
data$current_account = factor(data$current_account,
                              levels = c("none", "low", "moderate", "very high"))
data$purpose = factor(data$purpose)

# Target: "bad" is the class we want to detect, so make it the reference (positive) class
data$credit_risk = relevel(factor(data$credit_risk), ref = "bad")

str(data)
summary(data)

#save----
write_xlsx(data, "credit_clean.xlsx")

# Note: Excel does not keep factor levels. When loading in the modelling script, re-run:
# data$credit_risk = relevel(factor(data$credit_risk), ref = "bad")
# and convert the other character columns with factor().
