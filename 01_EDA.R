# 01_EDA.R - Exploratory data analysis of the credit data
# Run from the 10_Final_Project folder. Plots go to plots/

library(readxl)
library(ggplot2)
library(corrplot)

data = read_excel("group_project 2026.xlsx")
dir.create("plots", showWarnings = FALSE)

#structure----

str(data)
summary(data)

# The first column is just a row index (0..946), not a variable
# Column names have typos: credit_ammount, credit_drations
# Missing values are stored as the text "NA", so is.na() finds nothing
colSums(is.na(data))
colSums(data == "NA")
sum(duplicated(data[, -1]))  # 0 duplicates

#target----

# Proportion of bad applicants: ~31% bad, ~69% good -> imbalanced
table(data$credit_risk)
prop.table(table(data$credit_risk))

ggplot(data, aes(x = credit_risk, fill = credit_risk)) +
  geom_bar() + labs(title = "Credit risk", x = "", y = "Count") + theme_minimal()
ggsave("plots/01_target.png", width = 5, height = 4)

#numeric variables----

num_vars = c("age", "credit_ammount", "credit_drations")
summary(data[, num_vars])

# Distributions (credit amount and duration are right-skewed)
for (v in num_vars) {
  p = ggplot(data, aes(x = .data[[v]], fill = credit_risk)) +
    geom_density(alpha = 0.5) + labs(title = paste("Density of", v)) + theme_minimal()
  print(p)
  ggsave(paste0("plots/02_density_", v, ".png"), p, width = 6, height = 4)
}

# Boxplots by risk: bad applicants ask for larger, longer credits
for (v in num_vars) {
  p = ggplot(data, aes(x = credit_risk, y = .data[[v]], fill = credit_risk)) +
    geom_boxplot() + labs(title = paste(v, "by credit risk")) + theme_minimal()
  print(p)
  ggsave(paste0("plots/03_box_", v, ".png"), p, width = 5, height = 4)
}

# Means by risk group
aggregate(cbind(age, credit_ammount, credit_drations) ~ credit_risk, data = data, FUN = mean)

# Correlation: amount and duration are strongly correlated (~0.6)
corr = cor(data[, c(num_vars, "job_status")])
corr
png("plots/04_correlation.png", width = 600, height = 600)
corrplot(corr, method = "number")
dev.off()

#categorical variables----

cat_vars = c("gender", "job_status", "housing_status", "saving_accounts",
             "current_account", "purpose")

# Bad rate per category + chi-square test of independence with credit_risk
for (v in cat_vars) {
  cat("\n====", v, "====\n")
  tab = table(data[[v]], data$credit_risk)
  print(round(prop.table(tab, 1), 2))
  print(chisq.test(tab))

  p = ggplot(data, aes(x = factor(.data[[v]]), fill = credit_risk)) +
    geom_bar(position = "fill") +
    labs(title = paste("Credit risk by", v), x = v, y = "Proportion") +
    theme_minimal() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
  print(p)
  ggsave(paste0("plots/05_bar_", v, ".png"), p, width = 6, height = 4)
}

# Notes for the report:
# - current_account is the strongest signal: "low" 51% bad vs "NA" (no account) 12% bad
# - saving_accounts: "low"/"moderate" ~36% bad vs "high"/"very high"/"NA" <20%
# - housing: own 28% bad vs rent/free 41%; gender: female 37% vs male 29%
# - job_status (p=0.56) and purpose (p=0.09) are not significant on their own
# - purpose: a few categories are tiny (domestic appliances 12, vacation/others 12, repairs 20)
# - bad applicants have longer (24.7 vs 19.2 months) and larger (3928 vs 3003) credits
# - amount and duration correlate at 0.63
